;;;; ym2610.lisp - Yamaha YM2610 (OPNB): 4-ch 4-op FM + 3-ch SSG + 6-ch ADPCM-A + 1-ch ADPCM-B + Timers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared sound synthesizer used by SNK Neo Geo MVS/AES and Taito F2/B/Z arcade boards.
;;;;
;;;; 4-port interface (port 0..3):
;;;;   Port 0 W: Bank A address (00h..FFh)   | R: Status 0 (bit 1=Timer B, bit 0=Timer A)
;;;;   Port 1 W: Bank A data                 | R: SSG register read (00h..0Fh via dev.audio.ay8910)
;;;;   Port 2 W: Bank B address (00h..FFh)   | R: Status 1 (bit 7=ADPCM-B end, bits 5..0=ADPCM-A end)
;;;;   Port 3 W: Bank B data                 | R: Status 1 (mirror)

(in-package :dev.audio.ym2610)

(declaim (notinline ym2610-adpcma-read ym2610-adpcmb-read))

(defun ym2610-adpcma-read (addr)
  "read one byte from ADPCM-A sample ROM (redefined by machines)"
  (declare (type u32 addr) (ignore addr))
  0)

(defun ym2610-adpcmb-read (addr)
  "read one byte from ADPCM-B sample ROM (redefined by machines)"
  (declare (type u32 addr) (ignore addr))
  0)

(declaim (type (simple-array u8 (256)) *opnb-regs-a* *opnb-regs-b*)
         (type (simple-array u32 (16)) *opnb-phase* *opnb-pinc*)
         (type (simple-array u16 (16)) *opnb-eg*)
         (type (simple-array u8 (16)) *opnb-eg-state*)
         (type (simple-array s16 (4)) *opnb-fb0* *opnb-fb1*)
         (type (simple-array u16 (49)) *opnb-adpcma-step*)
         (type (simple-array s8 (16)) *opnb-adpcma-idx*)
         (type (simple-array u8 (6)) *opnb-aa-on* *opnb-aa-step* *opnb-aa-nib* *opnb-aa-pan* *opnb-aa-vol*)
         (type (simple-array u32 (6)) *opnb-aa-pos* *opnb-aa-end*)
         (type (simple-array s32 (6)) *opnb-aa-acc*)
         (type fm-timers *opnb-timers*)
         (type u8 *opnb-addr-a* *opnb-addr-b* *opnb-status0* *opnb-status1*
               *opnb-flag-mask* *opnb-eg-div* *opnb-aa-div* *opnb-aa-tl*
               *opnb-ab-on* *opnb-ab-rep* *opnb-ab-pan* *opnb-ab-vol* *opnb-ab-nib*)
         (type u16 *opnb-ab-deltan*)
         (type u32 *opnb-ab-pos* *opnb-ab-start* *opnb-ab-end* *opnb-ab-frac* *opnb-ab-step*)
         (type s32 *opnb-ab-acc* *opnb-out-l* *opnb-out-r*)
         (type u64 *opnb-writes*))

;; YM2610 ADPCM-A 49-entry step size table (standard Yamaha/Dialogic 12-bit scale)
(defparameter *opnb-adpcma-step*
  (make-array 49 :element-type 'u16
              :initial-contents
              '(  16   17   19   21   23   25   28   31   34   37   41   45   50   55   60   66
                  73   80   88   97  107  118  130  143  157  173  190  209  230  253  279  307
                 337  371  408  449  494  544  598  658  724  796  876  963 1060 1166 1282 1411
                1552)))

(defparameter *opnb-adpcma-idx*
  (make-array 16 :element-type 's8
              :initial-contents '(-1 -1 -1 -1 2 5 7 9 -1 -1 -1 -1 2 5 7 9)))

(defparameter *opnb-regs-a* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *opnb-regs-b* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *opnb-phase* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *opnb-pinc* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *opnb-eg* (make-array 16 :element-type 'u16 :initial-element 1023))
(defparameter *opnb-eg-state* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *opnb-fb0* (make-array 4 :element-type 's16 :initial-element 0))
(defparameter *opnb-fb1* (make-array 4 :element-type 's16 :initial-element 0))

;; 6 ADPCM-A channels
(defparameter *opnb-aa-on*   (make-array 6 :element-type 'u8  :initial-element 0))
(defparameter *opnb-aa-step* (make-array 6 :element-type 'u8  :initial-element 0))
(defparameter *opnb-aa-nib*  (make-array 6 :element-type 'u8  :initial-element 0))
(defparameter *opnb-aa-pan*  (make-array 6 :element-type 'u8  :initial-element 3))
(defparameter *opnb-aa-vol*  (make-array 6 :element-type 'u8  :initial-element 0))
(defparameter *opnb-aa-pos*  (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *opnb-aa-end*  (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *opnb-aa-acc*  (make-array 6 :element-type 's32 :initial-element 0))

(defparameter *opnb-timers* (make-fm-timers))
(defparameter *opnb-addr-a* 0)
(defparameter *opnb-addr-b* 0)
(defparameter *opnb-status0* 0)
(defparameter *opnb-status1* 0)
(defparameter *opnb-flag-mask* 0)
(defparameter *opnb-eg-div* 0)
(defparameter *opnb-aa-div* 0)
(defparameter *opnb-aa-tl* 0)

;; 1 ADPCM-B Delta-T channel
(defparameter *opnb-ab-on* 0)
(defparameter *opnb-ab-rep* 0)
(defparameter *opnb-ab-pan* 3)
(defparameter *opnb-ab-vol* 0)
(defparameter *opnb-ab-nib* 0)
(defparameter *opnb-ab-deltan* 0)
(defparameter *opnb-ab-pos* 0)
(defparameter *opnb-ab-start* 0)
(defparameter *opnb-ab-end* 0)
(defparameter *opnb-ab-frac* 0)
(defparameter *opnb-ab-step* 127)
(defparameter *opnb-ab-acc* 0)

(defparameter *opnb-out-l* 0)
(defparameter *opnb-out-r* 0)
(defparameter *opnb-writes* 0)

(defun ym2610-reset ()
  "reset YM2610 FM, SSG (dev.audio.ay8910), ADPCM-A/B, timers and stereo output"
  (ay-reset)
  (dotimes (i 256)
    (setf (aref *opnb-regs-a* i) 0
          (aref *opnb-regs-b* i) 0))
  (dotimes (i 16)
    (setf (aref *opnb-phase* i) 0
          (aref *opnb-pinc* i) 0
          (aref *opnb-eg* i) 1023
          (aref *opnb-eg-state* i) 0))
  (dotimes (ch 4)
    (setf (aref *opnb-fb0* ch) 0 (aref *opnb-fb1* ch) 0))
  (dotimes (ch 6)
    (setf (aref *opnb-aa-on* ch) 0 (aref *opnb-aa-step* ch) 0
          (aref *opnb-aa-nib* ch) 0 (aref *opnb-aa-pan* ch) 3
          (aref *opnb-aa-vol* ch) 0 (aref *opnb-aa-pos* ch) 0
          (aref *opnb-aa-end* ch) 0 (aref *opnb-aa-acc* ch) 0))
  (fm-timers-reset *opnb-timers*)
  (setq *opnb-addr-a* 0 *opnb-addr-b* 0 *opnb-status0* 0 *opnb-status1* 0
        *opnb-flag-mask* 0
        *opnb-eg-div* 0 *opnb-aa-div* 0 *opnb-aa-tl* 0
        *opnb-ab-on* 0 *opnb-ab-rep* 0 *opnb-ab-pan* 3 *opnb-ab-vol* 0
        *opnb-ab-nib* 0 *opnb-ab-deltan* 0 *opnb-ab-pos* 0 *opnb-ab-start* 0
        *opnb-ab-end* 0 *opnb-ab-frac* 0 *opnb-ab-step* 127 *opnb-ab-acc* 0
        *opnb-out-l* 0 *opnb-out-r* 0 *opnb-writes* 0)
  nil)

;;; ---- FM Helpers (4 channels: 0=A:ch1, 1=A:ch2, 2=B:ch1, 3=B:ch2) --------------------------------

(defun opnb-ch-reg (ch base)
  "read FM channel register for internal CH (0..3): bank A off 1/2 or bank B off 1/2"
  (declare (type u8 ch base))
  (let ((off (+ base 1 (logand ch 1))))
    (declare (type u8 off))
    (if (< ch 2) (aref *opnb-regs-a* off) (aref *opnb-regs-b* off))))

(defun opnb-op-reg (ch slot base)
  "read FM operator register for internal CH (0..3) and SLOT (0..3)"
  (declare (type u8 ch slot base))
  ;; OPN slot order in register space: 0->+0, 1->+8, 2->+4, 3->+12
  (let ((off (+ base (* (fm-reg-slot slot) 4) 1 (logand ch 1))))
    (declare (type u8 off))
    (if (< ch 2) (aref *opnb-regs-a* off) (aref *opnb-regs-b* off))))

(defun opnb-update-pinc (ch)
  (declare (type u8 ch))
  (let* ((fn-lo (opnb-ch-reg ch #xA0))
         (fn-hi (opnb-ch-reg ch #xA4))
         (fnum (logior fn-lo (ash (logand fn-hi #x07) 8)))
         (block (logand (ash fn-hi -3) 7))
         (base (ash (the u32 fnum) block)))
    (declare (type u8 fn-lo fn-hi block) (type u16 fnum) (type u32 base))
    (dotimes (s 4)
      (let* ((op (+ (* ch 4) s))
             (mul (logand (opnb-op-reg ch s #x30) #x0F)))
        (declare (type u8 op mul))
        (setf (aref *opnb-pinc* op) (logand (fm-mul-inc base mul) #xFFFFF)))))
  nil)

(defun opnb-eval-op (ch slot mod-in)
  (declare (type u8 ch slot) (type s32 mod-in))
  (let* ((op (+ (* ch 4) slot))
         (eg (aref *opnb-eg* op))
         (tl (ash (logand (opnb-op-reg ch slot #x40) #x7F) 3))
         (atten (min 1023 (+ eg tl)))
         (ph (logand (+ (ash (aref *opnb-phase* op) -12) (ash mod-in -3)) #xFF)))
    (declare (type u8 op ph) (type u16 eg tl atten))
    (fm-sin-eval ph atten 1020)))

(defun opnb-step-fm-eg ()
  (dotimes (op 16)
    (let* ((ch (ash op -2))
           (slot (logand op 3))
           (st (aref *opnb-eg-state* op))
           (eg (aref *opnb-eg* op)))
      (declare (type u8 ch slot st) (type u16 eg))
      (cond
        ((= st 1) ; Attack
         (let* ((ar (logand (opnb-op-reg ch slot #x50) #x1F))
                (step (if (= ar 0) 0 (max 1 (ash (+ 4 (logand ar 3)) (max 0 (- (ash ar -2) 2)))))))
           (declare (type u8 ar) (type u16 step))
           (if (or (>= ar 30) (<= eg step))
               (setf (aref *opnb-eg* op) 0 (aref *opnb-eg-state* op) 2)
               (setf (aref *opnb-eg* op) (- eg step)))))
        ((= st 2) ; Decay 1 -> Sustain Level
         (let* ((dr (logand (opnb-op-reg ch slot #x60) #x1F))
                (sl-raw (ash (opnb-op-reg ch slot #x80) -4))
                (sl (if (= sl-raw 15) 992 (ash sl-raw 5)))
                (step (if (= dr 0) 0 (max 1 (ash 1 (max 0 (- (ash dr -2) 2)))))))
           (declare (type u8 dr sl-raw) (type u16 sl step))
           (let ((neg (+ eg step)))
             (declare (type u16 neg))
             (if (>= neg sl)
                 (setf (aref *opnb-eg* op) (min 1023 sl) (aref *opnb-eg-state* op) 3)
                 (setf (aref *opnb-eg* op) neg)))))
        ((= st 3) ; Sustain Decay (SR)
         (let* ((sr (logand (opnb-op-reg ch slot #x70) #x1F))
                (step (if (= sr 0) 0 (max 1 (ash 1 (max 0 (- (ash sr -2) 3)))))))
           (declare (type u8 sr) (type u16 step))
           (when (> step 0)
             (let ((neg (+ eg step)))
               (setf (aref *opnb-eg* op) (min 1023 neg))
               (when (>= neg 1023) (setf (aref *opnb-eg-state* op) 0))))))
        ((= st 4) ; Release
         (let* ((rr (logand (opnb-op-reg ch slot #x80) #x0F))
                (step (max 1 (ash 1 (max 0 (- (ash rr -1) 1))))))
           (declare (type u8 rr) (type u16 step))
           (let ((neg (+ eg step)))
             (if (>= neg 1023)
                 (setf (aref *opnb-eg* op) 1023 (aref *opnb-eg-state* op) 0)
                 (setf (aref *opnb-eg* op) neg))))))))
  nil)

;;; ---- ADPCM-A (6 channels) & ADPCM-B (Delta-T 1 channel) ----------------------------------------

(defun opnb-step-adpcma ()
  (let ((sum-l 0) (sum-r 0))
    (declare (type s32 sum-l sum-r))
    (dotimes (ch 6)
      (when (= (aref *opnb-aa-on* ch) 1)
        (let* ((pos (aref *opnb-aa-pos* ch))
               (b (ym2610-adpcma-read pos))
               (nib (if (= (aref *opnb-aa-nib* ch) 0) (ash b -4) (logand b #x0F)))
               (si (aref *opnb-aa-step* ch))
               (step (aref *opnb-adpcma-step* si))
               (diff (ash (* (the u32 step) (+ (* (logand nib 7) 2) 1)) -3))
               (acc (aref *opnb-aa-acc* ch)))
          (declare (type u32 pos diff) (type u8 b nib si) (type u16 step) (type s32 acc))
          (setq acc (if (/= (logand nib 8) 0) (- acc (the s32 diff)) (+ acc (the s32 diff))))
          (when (> acc 2047) (setq acc 2047))
          (when (< acc -2048) (setq acc -2048))
          (setf (aref *opnb-aa-acc* ch) acc)
          (let ((nsi (+ (the s32 si) (the s32 (aref *opnb-adpcma-idx* nib)))))
            (declare (type s32 nsi))
            (when (< nsi 0) (setq nsi 0))
            (when (> nsi 48) (setq nsi 48))
            (setf (aref *opnb-aa-step* ch) nsi))
          (if (= (aref *opnb-aa-nib* ch) 0)
              (setf (aref *opnb-aa-nib* ch) 1)
              (progn
                (setf (aref *opnb-aa-nib* ch) 0)
                (setq pos (+ pos 1))
                (setf (aref *opnb-aa-pos* ch) pos)
                (when (> pos (aref *opnb-aa-end* ch))
                  (setf (aref *opnb-aa-on* ch) 0)
                  (let ((bit (ash 1 ch)))
                    (when (= (logand *opnb-flag-mask* bit) 0)
                      (setq *opnb-status1* (logior *opnb-status1* bit)))))))))
      (when (= (aref *opnb-aa-on* ch) 1)
        (let* ((vol (aref *opnb-aa-vol* ch))
               (pan (aref *opnb-aa-pan* ch))
               (scaled (ash (* (aref *opnb-aa-acc* ch) (+ (the s32 vol) 1)) -4)))
          (declare (type u8 vol pan) (type s32 scaled))
          (when (/= (logand pan 2) 0) (setq sum-l (+ sum-l scaled)))
          (when (/= (logand pan 1) 0) (setq sum-r (+ sum-r scaled))))))
    (setq *opnb-out-l* (+ *opnb-out-l* sum-l)
          *opnb-out-r* (+ *opnb-out-r* sum-r)))
  nil)

(defun opnb-step-adpcmb ()
  (when (= *opnb-ab-on* 1)
    (setq *opnb-ab-frac* (+ *opnb-ab-frac* *opnb-ab-deltan*))
    (loop while (>= *opnb-ab-frac* #x10000) do
      (setq *opnb-ab-frac* (- *opnb-ab-frac* #x10000))
      (let* ((b (ym2610-adpcmb-read *opnb-ab-pos*))
             (nib (if (= *opnb-ab-nib* 0) (ash b -4) (logand b #x0F)))
             (delta (ash (* *opnb-ab-step* (+ (* (logand nib 7) 2) 1)) -3))
             (acc *opnb-ab-acc*))
        (declare (type u8 b nib) (type u32 delta) (type s32 acc))
        (setq acc (if (/= (logand nib 8) 0) (- acc (the s32 delta)) (+ acc (the s32 delta))))
        (when (> acc 32767) (setq acc 32767))
        (when (< acc -32768) (setq acc -32768))
        (setq *opnb-ab-acc* acc)
        ;; Delta-T step scale factor by magnitude nibble (0..3: 0.9, 4: 1.2, 5: 1.6, 6: 2.0, 7: 2.4)
        (let* ((m (logand nib 7))
               (mul (case m (0 57) (1 57) (2 57) (3 57) (4 77) (5 102) (6 128) (t 153)))
               (ns (ash (* *opnb-ab-step* mul) -6)))
          (declare (type u8 m mul) (type u32 ns))
          (when (< ns 127) (setq ns 127))
          (when (> ns 24576) (setq ns 24576))
          (setq *opnb-ab-step* ns))
        (if (= *opnb-ab-nib* 0)
            (setq *opnb-ab-nib* 1)
            (progn
              (setq *opnb-ab-nib* 0
                    *opnb-ab-pos* (+ *opnb-ab-pos* 1))
              (when (> *opnb-ab-pos* *opnb-ab-end*)
                (if (= *opnb-ab-rep* 1)
                    (setq *opnb-ab-pos* *opnb-ab-start* *opnb-ab-step* 127 *opnb-ab-acc* 0)
                    (progn
                      (setq *opnb-ab-on* 0)
                      (when (= (logand *opnb-flag-mask* #x80) 0)
                        (setq *opnb-status1* (logior *opnb-status1* #x80))))))))))
    (let ((scaled (ash (* *opnb-ab-acc* (the s32 *opnb-ab-vol*)) -10)))
      (declare (type s32 scaled))
      (when (/= (logand *opnb-ab-pan* 2) 0) (setq *opnb-out-l* (+ *opnb-out-l* scaled)))
      (when (/= (logand *opnb-ab-pan* 1) 0) (setq *opnb-out-r* (+ *opnb-out-r* scaled)))))
  nil)

;;; ---- Host Register Interface (Ports 0..3) -------------------------------------------------------

(defun ym2610-irq-p ()
  (if (/= (logand *opnb-status0* #x03) 0) 1 0))

(defun ym2610-read (port)
  "read YM2610 port 0..3: 0=Status0, 1=SSG data, 2/3=Status1"
  (declare (type u8 port))
  (opnb-port-read port))

;; the FM registers that both banks have, the voice code reads them; OFFSETS as the OPN's
(defmacro define-opnb-voice-registers (device array first-channel)
  `(progn
     (defdevreg ,device detune-mul (#x30 :count 16) :place (aref ,array (+ #x30 i))
       :write ((opnb-update-pinc ,first-channel) (opnb-update-pinc ,(+ first-channel 1))))
     (defdevreg ,device total-level    (#x40 :count 16) :place (aref ,array (+ #x40 i)))
     (defdevreg ,device scale-attack   (#x50 :count 16) :place (aref ,array (+ #x50 i)))
     (defdevreg ,device decay1         (#x60 :count 16) :place (aref ,array (+ #x60 i)))
     (defdevreg ,device decay2         (#x70 :count 16) :place (aref ,array (+ #x70 i)))
     (defdevreg ,device level1-release (#x80 :count 16) :place (aref ,array (+ #x80 i)))
     ;; A0h..A3h fnum's low byte, A4h..A7h block and fnum's high bits
     (defdevreg ,device frequency (#xA0 :count 8) :place (aref ,array (+ #xA0 i))
       :write ((opnb-update-pinc ,first-channel) (opnb-update-pinc ,(+ first-channel 1))))
     (defdevreg ,device feedback-alg (#xB0 :count 4) :place (aref ,array (+ #xB0 i)))
     (defdevreg ,device pan-sens     (#xB4 :count 4) :place (aref ,array (+ #xB4 i)))))

;; bank A: SSG (shared dev.audio.ay8910), ADPCM-B (Delta-T), the timers, the FM keys and channels 0, 1
(defdevice opnb-a-reg :size #x100 :width 8 :rest-write ((setf (aref *opnb-regs-a* off) v)))
(defdevreg opnb-a-reg ssg (0 :count 16) :place (aref *opnb-regs-a* i) :write ((ay-write-addr i) (ay-write-data v)))
(defdevreg opnb-a-reg delta-control #x10 :place (aref *opnb-regs-a* #x10)
  :write ((when (/= (logand v #x01) 0)
            (setq *opnb-ab-on* 0 *opnb-ab-acc* 0 *opnb-ab-step* 127 *opnb-ab-nib* 0))
          (setq *opnb-ab-rep* (if (/= (logand v #x10) 0) 1 0))
          (when (/= (logand v #x80) 0)
            (setq *opnb-ab-on* 1
                  *opnb-ab-pos* *opnb-ab-start*
                  *opnb-ab-frac* 0 *opnb-ab-nib* 0
                  *opnb-ab-acc* 0 *opnb-ab-step* 127))))
(defdevreg opnb-a-reg delta-pan #x11 :place (aref *opnb-regs-a* #x11) :write ((setq *opnb-ab-pan* (ash v -6))))
(defdevreg opnb-a-reg delta-start (#x12 :count 2) :place (aref *opnb-regs-a* (+ #x12 i))
  :write ((setq *opnb-ab-start* (ash (logior (devreg opnb-a-reg delta-start 0) (ash (devreg opnb-a-reg delta-start 1) 8)) 8))))
(defdevreg opnb-a-reg delta-end (#x14 :count 2) :place (aref *opnb-regs-a* (+ #x14 i))
  :write ((setq *opnb-ab-end* (logior (ash (logior (devreg opnb-a-reg delta-end 0) (ash (devreg opnb-a-reg delta-end 1) 8)) 8) #xFF))))
(defdevreg opnb-a-reg delta-n (#x19 :count 2) :place (aref *opnb-regs-a* (+ #x19 i))
  :write ((setq *opnb-ab-deltan* (logior (devreg opnb-a-reg delta-n 0) (ash (devreg opnb-a-reg delta-n 1) 8)))))
(defdevreg opnb-a-reg delta-volume #x1B :place (aref *opnb-regs-a* #x1B) :write ((setq *opnb-ab-vol* v)))
(defdevreg opnb-a-reg flag-control #x1C :place (aref *opnb-regs-a* #x1C)
  :write ((setq *opnb-flag-mask* v
                *opnb-status1* (logand *opnb-status1* (logxor #xFF v)))))
(defdevreg opnb-a-reg timer-a-high  #x24 :place (aref *opnb-regs-a* #x24) :write ((fm-timers-write-ta-hi *opnb-timers* v)))
(defdevreg opnb-a-reg timer-a-low   #x25 :place (aref *opnb-regs-a* #x25) :write ((fm-timers-write-ta-lo *opnb-timers* v)))
(defdevreg opnb-a-reg timer-b       #x26 :place (aref *opnb-regs-a* #x26) :write ((fm-timers-write-tb *opnb-timers* v)))
(defdevreg opnb-a-reg timer-control #x27 :place (aref *opnb-regs-a* #x27)
  :write ((setq *opnb-status0* (fm-timers-write-ctrl *opnb-timers* v))))
;; bits 2..0: 1, 2 are channels 0, 1 and 5, 6 channels 2, 3; bits 7..4 the slots
(defdevreg opnb-a-reg key-on #x28 :place (aref *opnb-regs-a* #x28)
  :write ((let ((ch (case (logand v 7) (1 0) (2 1) (5 2) (6 3) (t 255))))
            (declare (type u8 ch))
            (when (< ch 4)
              (fm-key-slots *opnb-phase* *opnb-eg-state* ch v 4)))))
(define-opnb-voice-registers opnb-a-reg *opnb-regs-a* 0)
(define-device-access opnb-a-reg)

;; bank B: ADPCM-A's six channels and the FM channels 2, 3
(defdevice opnb-b-reg :size #x100 :width 8 :rest-write ((setf (aref *opnb-regs-b* off) v)))
(defdevreg opnb-b-reg adpcma-keys #x00 :place (aref *opnb-regs-b* #x00)
  ;; bit 7: the channels named in bits 5..0 stop, else they start
  :write ((dotimes (ch 6)
            (when (logbitp ch v)
              (if (/= (logand v #x80) 0)
                  (setf (aref *opnb-aa-on* ch) 0)
                  (let ((st (ash (logior (devreg opnb-b-reg start-low ch) (ash (devreg opnb-b-reg start-high ch) 8)) 8))
                        (en (logior (ash (logior (devreg opnb-b-reg end-low ch) (ash (devreg opnb-b-reg end-high ch) 8)) 8) #xFF)))
                    (declare (type u32 st en))
                    (setf (aref *opnb-aa-on* ch) 1
                          (aref *opnb-aa-pos* ch) st
                          (aref *opnb-aa-end* ch) en
                          (aref *opnb-aa-step* ch) 0
                          (aref *opnb-aa-nib* ch) 0
                          (aref *opnb-aa-acc* ch) 0)))))))
(defdevreg opnb-b-reg adpcma-total #x01 :place (aref *opnb-regs-b* #x01) :write ((setq *opnb-aa-tl* (logand v #x3F))))
(defdevreg opnb-b-reg pan-volume (#x08 :count 6) :place (aref *opnb-regs-b* (+ #x08 i))
  :write ((setf (aref *opnb-aa-pan* i) (ash v -6)
                (aref *opnb-aa-vol* i) (logand v #x1F))))
(defdevreg opnb-b-reg start-low  (#x10 :count 6) :place (aref *opnb-regs-b* (+ #x10 i)))
(defdevreg opnb-b-reg start-high (#x18 :count 6) :place (aref *opnb-regs-b* (+ #x18 i)))
(defdevreg opnb-b-reg end-low    (#x20 :count 6) :place (aref *opnb-regs-b* (+ #x20 i)))
(defdevreg opnb-b-reg end-high   (#x28 :count 6) :place (aref *opnb-regs-b* (+ #x28 i)))
(define-opnb-voice-registers opnb-b-reg *opnb-regs-b* 2)
(define-device-access opnb-b-reg)

;; the four ports: an index and its data for each bank; a read gives a status, or the SSG's register
(defdevice opnb-port :size 4 :width 8)
(defdevreg opnb-port address-a 0 :access :wo :place *opnb-addr-a* :write ((when (< v #x10) (ay-write-addr v))))
(defdevreg opnb-port status-0  0 :access :ro :place *opnb-status0*)
(defdevreg opnb-port data-a    1 :keep 0 :read (if (< *opnb-addr-a* #x10) (ay-read-data) #xFF)
  :write ((opnb-a-reg-write *opnb-addr-a* v)))
(defdevreg opnb-port address-b 2 :access :wo :place *opnb-addr-b*)
(defdevreg opnb-port status-1  2 :access :ro :place *opnb-status1*)
(defdevreg opnb-port data-b    3 :access :wo :keep 0 :write ((opnb-b-reg-write *opnb-addr-b* v)))
(defdevreg opnb-port status-1-b 3 :access :ro :place *opnb-status1*)
(define-device-access opnb-port)

(defun ym2610-write (port val)
  "write VAL to YM2610 port 0..3"
  (declare (type u8 port val))
  (setq *opnb-writes* (wrap 64 (+ *opnb-writes* 1)))
  (opnb-port-write port val)
  nil)

;;; ---- Sample Stepping ----------------------------------------------------------------------------

(defun ym2610-step ()
  "advance YM2610 by one FM sample (~55555 Hz at 8 MHz): timers, 4 FM ch, SSG, ADPCM-A & ADPCM-B"
  ;; Timer A & Timer B
  (setq *opnb-status0* (fm-timers-step *opnb-timers*))
  ;; Advance FM phases & EG
  (fm-step-phases *opnb-phase* *opnb-pinc* 16)
  (setq *opnb-eg-div* (+ *opnb-eg-div* 1))
  (when (>= *opnb-eg-div* 3)
    (setq *opnb-eg-div* 0)
    (opnb-step-fm-eg))
  ;; Mix 4 stereo FM channels
  (let ((acc-l 0) (acc-r 0))
    (declare (type s32 acc-l acc-r))
    (dotimes (ch 4)
      (let* ((b0 (opnb-ch-reg ch #xB0))
             (b4 (opnb-ch-reg ch #xB4))
             (alg (logand b0 7))
             (fb (logand (ash b0 -3) 7))
             (fb-in (fm-feedback fb (aref *opnb-fb0* ch) (aref *opnb-fb1* ch) 9))
             (o0 (opnb-eval-op ch 0 fb-in)))
        (declare (type u8 b0 b4 alg fb) (type s32 fb-in o0))
        (setf (aref *opnb-fb1* ch) (aref *opnb-fb0* ch)
              (aref *opnb-fb0* ch) o0)
        (let* ((o1 (opnb-eval-op ch 1 (if (or (= alg 0) (= alg 1) (= alg 3) (= alg 5)) o0 0)))
               (o2 (opnb-eval-op ch 2 (cond ((= alg 0) o1) ((= alg 2) 0) ((= alg 5) o0)
                                            ((= alg 1) (+ o0 o1)) (t 0))))
               (o3 (opnb-eval-op ch 3 (cond ((or (= alg 0) (= alg 1) (= alg 2) (= alg 3)) (+ o2 (if (= alg 2) o0 0)))
                                            ((= alg 4) o2) ((= alg 5) o0) (t 0))))
               (out (case alg
                      ((0 1 2 3) o3)
                      (4 (+ o1 o3))
                      ((5 6) (+ o1 o2 o3))
                      (t (+ o0 o1 o2 o3)))))
          (declare (type s32 o1 o2 o3 out))
          (when (logbitp 7 b4) (setq acc-l (+ acc-l out)))
          (when (logbitp 6 b4) (setq acc-r (+ acc-r out))))))
    ;; Mix SSG (shared dev.audio.ay8910)
    (ay-step)
    (let ((ssg (ash (ay-sample) -1)))
      (declare (type s32 ssg))
      (setq *opnb-out-l* (+ acc-l ssg)
            *opnb-out-r* (+ acc-r ssg))))
  ;; Step ADPCM-A (~18.5 kHz = 1/3 FM sample rate) & ADPCM-B
  (setq *opnb-aa-div* (+ *opnb-aa-div* 1))
  (when (>= *opnb-aa-div* 3)
    (setq *opnb-aa-div* 0)
    (opnb-step-adpcma))
  (opnb-step-adpcmb)
  nil)

(defun ym2610-sample-l () *opnb-out-l*)
(defun ym2610-sample-r () *opnb-out-r*)
