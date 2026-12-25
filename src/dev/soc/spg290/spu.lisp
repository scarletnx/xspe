;;;; spu.lisp - Sunplus SPG290 SPU: 16-channel PCM/ADPCM wavetable synthesizer & stereo DAC FIFO.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models 16 independent audio channels (8-bit signed PCM, 16-bit signed LE PCM,
;;;; and 4-bit IMA-ADPCM) with 16.16 fixed-point phase accumulators, loop points,
;;;; stereo left/right volume, plus a 4096-sample stereo DAC ping-pong FIFO ring
;;;; buffer with half-buffer interrupt (routed to INTC vector 63 [MAME]) and
;;;; programmable sample rate divider (`P_DAC_SAMPLE_CLK` [MAME]).
;;;; Exact SPU MMIO base (`0x080B0000`) and channel register offsets *(unverified)*.

(in-package :dev.soc.spg290)

(defconstant +spg-spu-channels+  16)
(defconstant +spg-spu-fifo-size+ 4096)       ; 4096 x 16-bit FIFO samples [MAME]
(defconstant +spg-spu-rate+      48000)      ; target stereo f32 output rate

(defstruct (spg-spu (:include dev) (:conc-name sspu-))
  (master-ctrl 1 :type u32)                  ; bit 0 SPU en, bit 1 DAC FIFO en
  (master-vol  #x7F7F :type u32)             ; bits 6:0 L vol, bits 14:8 R vol
  (dac-clk     #x08CA :type u32)             ; sample rate divider (108MHz / 48kHz = 2250 = 0x8CA)
  (ch-en       0 :type u32)                  ; 16-bit channel enable mask
  (irq-en      0 :type u32)                  ; bit 0 ch IRQ, bit 1 DAC FIFO half-buffer IRQ
  (irq-sts     0 :type u32)                  ; W1C status (bit 1 -> INTC vector 63 [MAME])
  ;; 16 PCM / ADPCM channels
  (ch-mode     (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (ch-addr     (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (ch-loop     (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (ch-end      (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (ch-phase    (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (ch-step     (make-array 16 :element-type 'u32 :initial-element #x10000) :type (simple-array u32 (16)))
  (ch-vol-l    (make-array 16 :element-type 'u8 :initial-element 127) :type (simple-array u8 (16)))
  (ch-vol-r    (make-array 16 :element-type 'u8 :initial-element 127) :type (simple-array u8 (16)))
  (ch-adpcm-pred (make-array 16 :element-type 's32 :initial-element 0) :type (simple-array s32 (16)))
  (ch-adpcm-idx  (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  ;; Stereo DAC ping-pong FIFO (4096 signed 16-bit samples: interleaved L, R)
  (fifo        (make-array 4096 :element-type 's16 :initial-element 0) :type (simple-array s16 (4096)))
  (fifo-rpos   0 :type u32)
  (fifo-wpos   0 :type u32)
  (fifo-cnt    0 :type u32)
  ;; Last mixed output stereo pair (s32, clamped to s16)
  (last-l      0 :type s32)
  (last-r      0 :type s32))

(defun sspu-sync-irq (spu)
  (declare (type spg-spu spu))
  (setf (dev-irq spu) (logand (sspu-irq-sts spu) (sspu-irq-en spu)))
  nil)

(defun sspu-reset (spu)
  (declare (type spg-spu spu))
  (dev-reset spu)
  (setf (sspu-master-ctrl spu) 1
        (sspu-master-vol spu)  #x7F7F
        (sspu-dac-clk spu)     #x08CA
        (sspu-ch-en spu)       0
        (sspu-irq-en spu)      0
        (sspu-irq-sts spu)     0
        (sspu-fifo-rpos spu)   0
        (sspu-fifo-wpos spu)   0
        (sspu-fifo-cnt spu)    0
        (sspu-last-l spu)      0
        (sspu-last-r spu)      0)
  (dotimes (i +spg-spu-channels+)
    (setf (aref (sspu-ch-mode spu) i)       0
          (aref (sspu-ch-addr spu) i)       0
          (aref (sspu-ch-loop spu) i)       0
          (aref (sspu-ch-end spu) i)        0
          (aref (sspu-ch-phase spu) i)      0
          (aref (sspu-ch-step spu) i)       #x10000
          (aref (sspu-ch-vol-l spu) i)      127
          (aref (sspu-ch-vol-r spu) i)      127
          (aref (sspu-ch-adpcm-pred spu) i) 0
          (aref (sspu-ch-adpcm-idx spu) i)  0))
  (dotimes (i +spg-spu-fifo-size+)
    (setf (aref (sspu-fifo spu) i) 0))
  nil)

(defun sspu-ch-enable-mask (spu) (declare (type spg-spu spu)) (sspu-ch-en spu))

;;; ---- IMA-ADPCM 4-bit decoder step (pure static helper, zero globals) -------

(defun sspu-ima-step-size (idx)
  "Standard 89-entry IMA-ADPCM quantizer step table."
  (declare (type u8 idx))
  (case idx
    (0 7) (1 8) (2 9) (3 10) (4 11) (5 12) (6 13) (7 14) (8 16) (9 17)
    (10 19) (11 21) (12 23) (13 25) (14 28) (15 31) (16 34) (17 37) (18 41) (19 45)
    (20 50) (21 55) (22 60) (23 66) (24 73) (25 80) (26 88) (27 97) (28 107) (29 118)
    (30 130) (31 143) (32 157) (33 173) (34 190) (35 209) (36 230) (37 253) (38 279) (39 307)
    (40 337) (41 371) (42 408) (43 449) (44 494) (45 544) (46 598) (47 658) (48 724) (49 796)
    (50 876) (51 963) (52 1060) (53 1166) (54 1282) (55 1411) (56 1552) (57 1707) (58 1878) (59 2066)
    (60 2272) (61 2499) (62 2749) (63 3024) (64 3327) (65 3660) (66 4026) (67 4428) (68 4871) (69 5358)
    (70 5894) (71 6484) (72 7132) (73 7845) (74 8630) (75 9493) (76 10442) (77 11487) (78 12635) (79 13899)
    (80 15289) (81 16818) (82 18500) (83 20350) (84 22385) (85 24623) (86 27086) (87 29794) (t 32767)))

(defun sspu-adpcm-step (spu ch nibble)
  "Decode one 4-bit IMA-ADPCM NIBBLE for channel CH, updating predictor and step index -> s32."
  (declare (type spg-spu spu) (type u32 ch) (type u8 nibble))
  (let* ((k (logand ch 15))
         (idx (aref (sspu-ch-adpcm-idx spu) k))
         (step (sspu-ima-step-size idx))
         (diff (ash step -3))
         (pred (aref (sspu-ch-adpcm-pred spu) k)))
    (declare (type u32 k) (type u8 idx) (type s32 step diff pred))
    (when (logbitp 2 nibble) (setq diff (+ diff step)))
    (when (logbitp 1 nibble) (setq diff (+ diff (ash step -1))))
    (when (logbitp 0 nibble) (setq diff (+ diff (ash step -2))))
    (if (logbitp 3 nibble)
        (setq pred (- pred diff))
        (setq pred (+ pred diff)))
    (when (> pred 32767) (setq pred 32767))
    (when (< pred -32768) (setq pred -32768))
    (let* ((adj (case (logand nibble 7) (4 2) (5 4) (6 6) (7 8) (t -1)))
           (nidx (+ (the s32 idx) adj)))
      (declare (type s32 adj nidx))
      (when (< nidx 0) (setq nidx 0))
      (when (> nidx 88) (setq nidx 88))
      (setf (aref (sspu-ch-adpcm-pred spu) k) pred
            (aref (sspu-ch-adpcm-idx spu) k) (logand nidx #xFF)))
    pred))

;;; ---- DAC FIFO helpers ------------------------------------------------------

(defun sspu-fifo-push (spu sample)
  (declare (type spg-spu spu) (type s32 sample))
  (let ((clamped (cond ((> sample 32767) 32767)
                       ((< sample -32768) -32768)
                       (t sample))))
    (declare (type s16 clamped))
    (when (< (sspu-fifo-cnt spu) +spg-spu-fifo-size+)
      (setf (aref (sspu-fifo spu) (sspu-fifo-wpos spu)) clamped
            (sspu-fifo-wpos spu) (logand (+ (sspu-fifo-wpos spu) 1) (- +spg-spu-fifo-size+ 1))
            (sspu-fifo-cnt spu) (+ (sspu-fifo-cnt spu) 1))))
  nil)

(defun sspu-fifo-pop (spu)
  (declare (type spg-spu spu))
  (if (= (sspu-fifo-cnt spu) 0)
      0
      (let ((s (aref (sspu-fifo spu) (sspu-fifo-rpos spu))))
        (declare (type s16 s))
        (setf (sspu-fifo-rpos spu) (logand (+ (sspu-fifo-rpos spu) 1) (- +spg-spu-fifo-size+ 1))
              (sspu-fifo-cnt spu) (- (sspu-fifo-cnt spu) 1))
        ;; Trigger half-buffer refill IRQ (vector 63 [MAME]) when FIFO drops to half
        (when (= (sspu-fifo-cnt spu) 2048)
          (setf (sspu-irq-sts spu) (logior (sspu-irq-sts spu) 2))
          (sspu-sync-irq spu))
        s)))

(defun sspu-mix-sample-l (spu add-l)
  "Combine DAC FIFO left sample with channel mix ADD-L, apply master volume -> s32."
  (declare (type spg-spu spu) (type s32 add-l))
  (let* ((fifo-s (if (logbitp 1 (sspu-master-ctrl spu)) (the s32 (sspu-fifo-pop spu)) 0))
         (vol (ldb (byte 7 0) (sspu-master-vol spu)))
         (sum (ash (* (+ add-l fifo-s) (the s32 vol)) -7)))
    (declare (type s32 fifo-s sum) (type u32 vol))
    (when (> sum 32767) (setq sum 32767))
    (when (< sum -32768) (setq sum -32768))
    (setf (sspu-last-l spu) sum)
    sum))

(defun sspu-mix-sample-r (spu add-r)
  "Combine DAC FIFO right sample with channel mix ADD-R, apply master volume -> s32."
  (declare (type spg-spu spu) (type s32 add-r))
  (let* ((fifo-s (if (logbitp 1 (sspu-master-ctrl spu)) (the s32 (sspu-fifo-pop spu)) 0))
         (vol (ldb (byte 7 8) (sspu-master-vol spu)))
         (sum (ash (* (+ add-r fifo-s) (the s32 vol)) -7)))
    (declare (type s32 fifo-s sum) (type u32 vol))
    (when (> sum 32767) (setq sum 32767))
    (when (< sum -32768) (setq sum -32768))
    (setf (sspu-last-r spu) sum)
    sum))

;;; ---- SPU MMIO Registers (0x080B0000, 64 KiB) -------------------------------

(defdevice spg-spu-regs :size #x10000 :width 32 :lanes t :state (spg-spu spu :declared t)
  :rest (dev-read spu off)
  :rest-write ((dev-store spu off v mask)))

;; Global SPU & DAC FIFO control registers *(unverified offsets)*
(defdevreg spg-spu-regs master-ctrl #x0000 :place (sspu-master-ctrl spu) :reset 1)
(defdevreg spg-spu-regs master-vol  #x0004 :place (sspu-master-vol spu) :reset #x7F7F)
(defdevreg spg-spu-regs dac-clk     #x0008 :place (sspu-dac-clk spu) :reset #x08CA)
(defdevreg spg-spu-regs ch-en       #x000C :place (sspu-ch-en spu) :reset 0 :keep #xFFFF)
(defdevreg spg-spu-regs ch-key-on   #x0010 :keep 0 :read (sspu-ch-en spu)
  :write ((let ((m (logand written #xFFFF)))
            (declare (type u32 m))
            (setf (sspu-ch-en spu) (logior (sspu-ch-en spu) m))
            (dotimes (k +spg-spu-channels+)
              (when (logbitp k m)
                (setf (aref (sspu-ch-phase spu) k) 0
                      (aref (sspu-ch-adpcm-pred spu) k) 0
                      (aref (sspu-ch-adpcm-idx spu) k) 0))))))
(defdevreg spg-spu-regs ch-key-off  #x0014 :keep 0 :read 0
  :write ((setf (sspu-ch-en spu) (logand (sspu-ch-en spu) (wrap 32 (lognot written))))))
(defdevreg spg-spu-regs irq-en      #x0018 :place (sspu-irq-en spu) :reset 0
  :write ((sspu-sync-irq spu)))
(defdevreg spg-spu-regs irq-sts     #x001C :place (sspu-irq-sts spu) :reset 0
  :fields ((sts 0 32 :w1c))
  :write ((sspu-sync-irq spu)))
(defdevreg spg-spu-regs fifo-sts    #x0020 :access :ro :moves t
  :read (logior (sspu-fifo-cnt spu)
                (if (= (sspu-fifo-cnt spu) 0) #x10000 0)
                (if (<= (sspu-fifo-cnt spu) 2048) #x20000 0)
                (if (>= (sspu-fifo-cnt spu) +spg-spu-fifo-size+) #x40000 0)))
;; Writing a 32-bit word to fifo-data pushes stereo s16 pair: low16=L, high16=R
(defdevreg spg-spu-regs fifo-data   #x0024 :keep 0 :read 0
  :write ((let* ((lo (logand written #xFFFF))
                 (hi (ldb (byte 16 16) written))
                 (sl (if (logbitp 15 lo) (- lo #x10000) lo))
                 (sr (if (logbitp 15 hi) (- hi #x10000) hi)))
            (declare (type u32 lo hi) (type s32 sl sr))
            (sspu-fifo-push spu sl)
            (sspu-fifo-push spu sr))))

;; 16 channel register banks at +0100h..+02FFh (0x20 stride per channel) *(unverified)*
(defmacro def-spg-spu-channels ()
  `(progn
     (defdevreg spg-spu-regs ch-mode (#x0100 :count 16 :stride #x0020)
       :place (aref (sspu-ch-mode spu) i))
     (defdevreg spg-spu-regs ch-addr (#x0104 :count 16 :stride #x0020)
       :place (aref (sspu-ch-addr spu) i))
     (defdevreg spg-spu-regs ch-loop (#x0108 :count 16 :stride #x0020)
       :place (aref (sspu-ch-loop spu) i))
     (defdevreg spg-spu-regs ch-end  (#x010C :count 16 :stride #x0020)
       :place (aref (sspu-ch-end spu) i))
     (defdevreg spg-spu-regs ch-step (#x0110 :count 16 :stride #x0020)
       :place (aref (sspu-ch-step spu) i))
     (defdevreg spg-spu-regs ch-vol  (#x0114 :count 16 :stride #x0020)
       :keep 0
       :read (logior (aref (sspu-ch-vol-l spu) i) (ash (aref (sspu-ch-vol-r spu) i) 8))
       :write ((setf (aref (sspu-ch-vol-l spu) i) (logand written #x7F)
                     (aref (sspu-ch-vol-r spu) i) (ldb (byte 7 8) written))))))

(def-spg-spu-channels)

(define-device-access spg-spu-regs :read sspu-read :write sspu-write :reset sspu-reg-reset)
