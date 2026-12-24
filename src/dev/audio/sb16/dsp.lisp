;;;; dsp.lisp - the Sound Blaster's DSP: reset, the command set of versions 1.05 to 4.05, its DMA, ADPCM, IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One card of five models, chosen by the machine's option (-device sb16,
;;;; sbpro2, sbpro, sb2, sb1): the DSP's version (1.05, 2.01, 3.00, 3.02,
;;;; 4.05), its mixer (none, the CT1345 of the Pro, the CT1745 of the SB16),
;;;; its FM (an OPL2, two on the first Pro, an OPL3) and, on the SB16, the
;;;; 16-bit DMA channel and the MPU-401 UART. From [SB16HW] (Creative's
;;;; programming guide) and [86BOX] snd_sb_dsp.c for what a program sees.
;;;;
;;;; The DSP's ports, from the card's base 2x0h:
;;;;
;;;;   2x6h  write: a 1 then a 0 resets the DSP: its DMA stopped, its queue
;;;;         emptied, then AAh to read
;;;;   2xAh  read: the next byte of the DSP's answers (the last again when
;;;;         there is none)
;;;;   2xCh  write: a command, then its parameter bytes; read: the write
;;;;         buffer's status, bit 7 clear (ready): 7Fh (2Ah before the SB16)
;;;;   2xEh  read: bit 7 set when the DSP has a byte to read (FFh/7Fh; AAh/2Ah
;;;;         before the SB16); the read acknowledges the 8-bit IRQ (every IRQ
;;;;         before the SB16)
;;;;   2xFh  read: the SB16's acknowledge of the 16-bit IRQ
;;;;
;;;; The commands are declared below (SB-DSP), each with its parameter bytes; one is refused by name before the version
;;;; that has it. There is no input device: an input transfer writes silence at the rate (counted). On the SB16 the
;;;; speaker does not mute the DMA's output. A command not declared (the ASP's 0xh, E2h's DMA identification, MIDI's
;;;; read modes 30h-37h) is refused once by its number.
;;;;
;;;; Time: the DSP takes a sample (a frame of a stereo SB16 transfer) at each
;;;; tick of its rate, from the time the rate was set or the DMA started
;;;; (SB-CATCH-UP brings it to the machine's time before each access). At a
;;;; tick it reads the DMA (src/dev/bus/isa: ISADMA-READ), decodes the sample and
;;;; gives the output, the DAC's level, as a frame of its source (SB-DSP-SRC)
;;;; at the rate. The Pro's stereo (mixer 0Eh bit 1) is its 8-bit transfers
;;;; alternating left and right, a byte a tick. The 2-bit ADPCM table's entry
;;;; 21 is 6 in [86BOX] (from DOSBox), where 16 would make its row symmetric;
;;;; it is kept as [86BOX] has it *unverified*.
;;;;
;;;; Not described: the high-speed mode's refusal of commands until a reset
;;;; (here the DSP takes them), the DSP's busy time after a command, the
;;;; SB16's FIFO (the commands' bit 1).

(in-package :dev.audio.sb16)

(defconstant +sb-v1+ 1)     ; SB 1.x, DSP 1.05
(defconstant +sb-v2+ 2)     ; SB 2.0, DSP 2.01
(defconstant +sb-pro+ 3)    ; SB Pro, DSP 3.00, two OPL2s
(defconstant +sb-pro2+ 4)   ; SB Pro 2, DSP 3.02, an OPL3
(defconstant +sb-16+ 5)     ; SB16, DSP 4.05, an OPL3, the CT1745, an MPU-401

;; the DMA's formats
(defconstant +f-u8+ 0)
(defconstant +f-s8+ 1)
(defconstant +f-u8s+ 2)     ; stereo frames
(defconstant +f-s8s+ 3)
(defconstant +f-adpcm4+ 4)
(defconstant +f-adpcm26+ 5)
(defconstant +f-adpcm2+ 6)

(defmacro sb-arr (type n init) `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (sb (:conc-name sb-))
  (card (make-isa-card) :type isa-card)
  (version 5 :type u8)
  (opl (make-opl) :type opl)
  (dsp-src (make-aud-src) :type aud-src)
  (reset-latch 0 :type u8)
  (rq (sb-arr u8 64 0) :type (simple-array u8 (64)))
  (rhead 0 :type u32) (rn 0 :type u32) (rlast 0 :type u32)
  (cmd 0 :type u32) (need 0 :type u32) (nargs 0 :type u32)
  (args (sb-arr u8 4 0) :type (simple-array u8 (4)))
  (rate 0 :type u32) (block 2047 :type u32) (test 0 :type u8) (speaker 0 :type u8)
  ;; the 8-bit and 16-bit DMA
  (en8 0 :type u8) (auto8 0 :type u8) (fmt8 0 :type u8) (len8 0 :type s32) (autolen8 0 :type s32)
  (pause8 0 :type u8) (out8 1 :type u8) (exit8 0 :type u8)
  (en16 0 :type u8) (auto16 0 :type u8) (signed16 0 :type u8) (stereo16 0 :type u8) (len16 0 :type s32)
  (autolen16 0 :type s32) (pause16 0 :type u8) (out16 1 :type u8) (exit16 0 :type u8)
  ;; ADPCM
  (ref 0 :type s32) (stp 0 :type s32) (dat2 0 :type u32) (dacpos 0 :type u32)
  (silence -1 :type s32)
  (dac-l 0 :type s32) (dac-r 0 :type s32) (leftright 0 :type u8)
  (irq8 0 :type u8) (irq16 0 :type u8) (irqmpu 0 :type u8)
  ;; time: ticks of the rate since TBASE (the machine's time, in its HZ)
  (tbase 0 :type u64) (tdone 0 :type u64) (hz 1 :type u64) (frames 0 :type u64) (inputs 0 :type u64)
  ;; the mixer (mixer.lisp)
  (mixreg (sb-arr u8 256 0) :type (simple-array u8 (256)))
  (mixidx 0 :type u32)
  ;; the MPU-401 UART (mpu.lisp)
  (mpu-uart 0 :type u8) (mpu-ack 0 :type u32)
  (midi (sb-arr u8 256 0) :type (simple-array u8 (256)))
  (midi-head 0 :type u32) (midi-n 0 :type u32) (midi-count 0 :type u64)
  (refused 0 :type u64))

(defun sb-dsp-rate (b) (declare (type sb b)) (sb-rate b))
(defun sb-irq-status (b) (declare (type sb b)) (logior (sb-irq8 b) (ash (sb-irq16 b) 1) (ash (sb-irqmpu b) 2)))

(defun sb-refuse (b bit what)
  "the reason BIT (0-63) said once: WHAT names it, a command's number when BIT is 0-15 ... (see the callers)"
  (declare (type sb b) (type u32 bit what))
  (unless (logbitp bit (sb-refused b))
    (setf (sb-refused b) (logior (sb-refused b) (ash 1 bit)))
    (case bit
      (0 (say 0 "sb: DSP command " (hex what 2) " is not described: refused"))
      (1 (say 0 "sb: DSP command " (hex what 2) " is not in this model's DSP: refused"))
      (2 (say 1 "sb: an input transfer: there is no input device, the DMA writes silence"))
      (3 (say 0 "sb: the MPU-401's intelligent mode (command " (hex what 2) ") is not described: refused"))
      (4 (say 1 "sb: MIDI out has no synthesizer yet: its bytes are counted"))
      (6 (say 0 "sb: the first Pro's right OPL2 (2x2h, 2x3h) is not described: its writes are dropped"))
      (t (say 0 "sb: mixer register " (hex what 2) " is kept and not applied to the output"))))
  nil)

;;; ---- the read queue ------------------------------------------------------------------------------------

(defun rq-put (b v)
  (declare (type sb b) (type u32 v))
  (when (< (sb-rn b) 64)
    (setf (aref (sb-rq b) (logand (+ (sb-rhead b) (sb-rn b)) 63)) (logand v #xFF) (sb-rn b) (+ (sb-rn b) 1)))
  nil)

(defun rq-get (b)
  "the next byte to read at 2xAh: the last one again when there is none"
  (declare (type sb b))
  (when (> (sb-rn b) 0)
    (setf (sb-rlast b) (aref (sb-rq b) (sb-rhead b)) (sb-rhead b) (logand (+ (sb-rhead b) 1) 63) (sb-rn b) (- (sb-rn b) 1)))
  (sb-rlast b))

;;; ---- ADPCM ([86BOX], from DOSBox: Creative's ADPCM steps) -------------------------------------------------

;; the steps' tables, as [86BOX] has them (from DOSBox); an adjust is a byte added to the signed step byte
(defparameter *sb-scale4* (make-array 64 :element-type '(signed-byte 32) :initial-contents '(0 1 2 3 4 5 6 7 0 -1 -2 -3 -4 -5 -6 -7 1 3 5 7 9 11 13 15 -1 -3 -5 -7 -9 -11 -13 -15 2 6 10 14 18 22 26 30 -2 -6 -10 -14 -18 -22 -26 -30 4 12 20 28 36 44 52 60 -4 -12 -20 -28 -36 -44 -52 -60)))
(declaim (type (simple-array (signed-byte 32) (64)) *sb-scale4*))
(defun scale4 (i) (declare (type u32 i)) (aref *sb-scale4* i))
(defparameter *sb-adjust4* (make-array 64 :element-type '(signed-byte 32) :initial-contents '(0 0 0 0 0 16 16 16 0 0 0 0 0 16 16 16 -16 0 0 0 0 16 16 16 -16 0 0 0 0 16 16 16 -16 0 0 0 0 16 16 16 -16 0 0 0 0 16 16 16 -16 0 0 0 0 0 0 0 -16 0 0 0 0 0 0 0)))
(declaim (type (simple-array (signed-byte 32) (64)) *sb-adjust4*))
(defun adjust4 (i) (declare (type u32 i)) (aref *sb-adjust4* i))
(defparameter *sb-scale26* (make-array 40 :element-type '(signed-byte 32) :initial-contents '(0 1 2 3 0 -1 -2 -3 1 3 5 7 -1 -3 -5 -7 2 6 10 14 -2 -6 -10 -14 4 12 20 28 -4 -12 -20 -28 5 15 25 35 -5 -15 -25 -35)))
(declaim (type (simple-array (signed-byte 32) (40)) *sb-scale26*))
(defun scale26 (i) (declare (type u32 i)) (aref *sb-scale26* i))
(defparameter *sb-adjust26* (make-array 40 :element-type '(signed-byte 32) :initial-contents '(0 0 0 8 0 0 0 8 -8 0 0 8 -8 0 0 8 -8 0 0 8 -8 0 0 8 -8 0 0 8 -8 0 0 8 -8 0 0 0 -8 0 0 0)))
(declaim (type (simple-array (signed-byte 32) (40)) *sb-adjust26*))
(defun adjust26 (i) (declare (type u32 i)) (aref *sb-adjust26* i))
(defparameter *sb-scale2* (make-array 24 :element-type '(signed-byte 32) :initial-contents '(0 1 0 -1 1 3 -1 -3 2 6 -2 -6 4 12 -4 -12 8 24 -8 -24 6 48 -16 -48)))
(declaim (type (simple-array (signed-byte 32) (24)) *sb-scale2*))
(defun scale2 (i) (declare (type u32 i)) (aref *sb-scale2* i))
(defparameter *sb-adjust2* (make-array 24 :element-type '(signed-byte 32) :initial-contents '(0 4 0 4 -4 4 -4 4 -4 4 -4 4 -4 4 -4 4 -4 4 -4 4 -4 0 -4 0)))
(declaim (type (simple-array (signed-byte 32) (24)) *sb-adjust2*))
(defun adjust2 (i) (declare (type u32 i)) (aref *sb-adjust2* i))

(defun adpcm-step (b code lim kind)
  "an ADPCM CODE (its bits) through the step and reference: KIND 0 4-bit, 1 2.6-bit, 2 2-bit -> the 8-bit sample"
  (declare (type sb b) (type u32 code lim kind))
  (let* ((ti (max 0 (min lim (+ code (sb-stp b)))))
         (sc (case kind (0 (scale4 ti)) (1 (scale26 ti)) (t (scale2 ti))))
         (ad (case kind (0 (adjust4 ti)) (1 (adjust26 ti)) (t (adjust2 ti))))
         (r (+ (sb-ref b) sc)))
    (declare (type s32 ti sc ad r))
    (setf (sb-ref b) (max 0 (min 255 r)))
    ;; the step is a signed byte: [86BOX]'s (int8_t)((step + adjust) & 0xff)
    (setf (sb-stp b) (sext 8 (logand (+ (sb-stp b) ad) #xFF)))
    (sb-ref b)))

;;; ---- the DMA ----------------------------------------------------------------------------------------------

(defun sb-dma8 (b dma)
  "a byte from the card's 8-bit channel, or +ISADMA-NONE+"
  (declare (type sb b) (type isadma dma))
  (let ((v (isadma-read dma (isa-card-dma (sb-card b)))))
    (declare (type u32 v))
    (if (= v +isadma-none+) v (logand v #xFF))))

(defun sb-dma16 (b dma)
  "a word from the SB16's 16-bit channel (its 8-bit one when they are the same: two bytes), or +ISADMA-NONE+"
  (declare (type sb b) (type isadma dma))
  (let ((ch (isa-card-dma16 (sb-card b))))
    (declare (type u32 ch))
    (if (< ch 4)
        (let ((lo (isadma-read dma ch)))
          (declare (type u32 lo))
          (if (= lo +isadma-none+) lo
              (let ((hi (isadma-read dma ch)))
                (declare (type u32 hi))
                (if (= hi +isadma-none+) hi (logior (logand lo #xFF) (ash (logand hi #xFF) 8))))))
        (let ((v (isadma-read dma ch)))
          (declare (type u32 v))
          (if (= v +isadma-none+) v (logand v #xFFFF))))))

(defun pro-stereo-p (b)
  (declare (type sb b))
  (and (or (= (sb-version b) +sb-pro+) (= (sb-version b) +sb-pro2+)) (logbitp 1 (aref (sb-mixreg b) #x0E))))

(defun put-mono (b s)
  "an 8-bit transfer's sample S (s16): both sides, or the next side in the Pro's stereo"
  (declare (type sb b) (type s32 s))
  (if (pro-stereo-p b)
      (progn (if (= (sb-leftright b) 0) (setf (sb-dac-l b) s) (setf (sb-dac-r b) s))
             (setf (sb-leftright b) (logxor (sb-leftright b) 1)))
      (setf (sb-dac-l b) s (sb-dac-r b) s))
  nil)

(defun u8-s16 (v) (declare (type u32 v)) (ash (- (logand v #xFF) 128) 8))
(defun s8-s16 (v) (declare (type u32 v)) (ash (sext 8 (logand v #xFF)) 8))

(defun tick8 (b dma)
  "one tick of the 8-bit DMA: a sample read, decoded and made the output"
  (declare (type sb b) (type isadma dma))
  (let ((f (sb-fmt8 b)))
    (declare (type u32 f))
    (cond
      ((= (sb-out8 b) 0)
       (unless (= (isadma-write dma (isa-card-dma (sb-card b)) (if (= f +f-s8+) 0 #x80)) +isadma-none+)
         (setf (sb-len8 b) (- (sb-len8 b) 1) (sb-inputs b) (+ (sb-inputs b) 1))))
      ((<= f +f-s8+)
       (let ((v (sb-dma8 b dma)))
         (declare (type u32 v))
         (unless (= v +isadma-none+)
           (put-mono b (if (= f +f-u8+) (u8-s16 v) (s8-s16 v)))
           (setf (sb-len8 b) (- (sb-len8 b) 1)))))
      ((<= f +f-s8s+)
       (let ((l (sb-dma8 b dma)))
         (declare (type u32 l))
         (unless (= l +isadma-none+)
           (let ((r (sb-dma8 b dma)))
             (declare (type u32 r))
             (unless (= r +isadma-none+)
               (if (= f +f-u8s+)
                   (setf (sb-dac-l b) (u8-s16 l) (sb-dac-r b) (u8-s16 r))
                   (setf (sb-dac-l b) (s8-s16 l) (sb-dac-r b) (s8-s16 r)))
               (setf (sb-len8 b) (- (sb-len8 b) 2)))))))
      (t
       ;; ADPCM: the codes of the byte read last, high first; the next byte when they are used up
       (let* ((kind (- f +f-adpcm4+)) (per (case kind (0 2) (1 3) (t 4))) (d (sb-dat2 b)) (pos (sb-dacpos b))
              (code (case kind
                      (0 (if (= pos 0) (ash d -4) (logand d #xF)))
                      (1 (case pos (0 (ash d -5)) (1 (logand (ash d -2) 7)) (t (logand (ash d 1) 7))))
                      (t (logand (ash d (- (* 2 (- 3 pos)))) 3))))
              (s (adpcm-step b code (case kind (0 63) (1 39) (t 23)) kind)))
         (declare (type u32 kind per d pos code s))
         (put-mono b (u8-s16 s))
         (setf (sb-dacpos b) (+ pos 1))
         (when (>= (sb-dacpos b) per)
           (setf (sb-dacpos b) 0)
           (let ((v (sb-dma8 b dma)))
             (declare (type u32 v))
             (unless (= v +isadma-none+) (setf (sb-dat2 b) v)))
           (setf (sb-len8 b) (- (sb-len8 b) 1))))))
    (when (< (sb-len8 b) 0)
      (if (and (= (sb-auto8 b) 1) (= (sb-exit8 b) 0))
          (setf (sb-len8 b) (sb-autolen8 b))
          (setf (sb-en8 b) 0 (sb-exit8 b) 0))
      (setf (sb-irq8 b) 1)))
  nil)

(defun tick16 (b dma)
  "one tick of the SB16's 16-bit DMA"
  (declare (type sb b) (type isadma dma))
  (if (= (sb-out16 b) 0)
      (let ((ch (isa-card-dma16 (sb-card b))) (n (if (= (sb-stereo16 b) 1) 2 1)))
        (declare (type u32 ch n))
        (dotimes (k n)
          (unless (= (isadma-write dma ch (if (= (sb-signed16 b) 1) 0 #x8000)) +isadma-none+)
            (setf (sb-len16 b) (- (sb-len16 b) 1) (sb-inputs b) (+ (sb-inputs b) 1)))))
      (let ((l (sb-dma16 b dma)))
        (declare (type u32 l))
        (unless (= l +isadma-none+)
          (let ((r (if (= (sb-stereo16 b) 1) (sb-dma16 b dma) l)))
            (declare (type u32 r))
            (unless (= r +isadma-none+)
              (if (= (sb-signed16 b) 1)
                  (setf (sb-dac-l b) (sext 16 l) (sb-dac-r b) (sext 16 r))
                  (setf (sb-dac-l b) (- l 32768) (sb-dac-r b) (- r 32768)))
              (setf (sb-len16 b) (- (sb-len16 b) (if (= (sb-stereo16 b) 1) 2 1))))))))
  (when (< (sb-len16 b) 0)
    (if (and (= (sb-auto16 b) 1) (= (sb-exit16 b) 0))
        (setf (sb-len16 b) (sb-autolen16 b))
        (setf (sb-en16 b) 0 (sb-exit16 b) 0))
    (setf (sb-irq16 b) 1))
  nil)

(defun dsp-tick (b dma)
  "one tick of the DSP's rate: silence, the 8-bit or the 16-bit transfer; then its output frame"
  (declare (type sb b) (type isadma dma))
  (cond ((>= (sb-silence b) 0)
         (setf (sb-dac-l b) 0 (sb-dac-r b) 0 (sb-silence b) (- (sb-silence b) 1))
         (when (< (sb-silence b) 0) (setf (sb-irq8 b) 1)))
        ((and (= (sb-en8 b) 1) (= (sb-pause8 b) 0)) (tick8 b dma))
        ((and (= (sb-en16 b) 1) (= (sb-pause16 b) 0)) (tick16 b dma))
        (t nil))
  (setf (sb-frames b) (+ (sb-frames b) 1))
  (if (and (= (sb-speaker b) 0) (< (sb-version b) +sb-16+))
      (aud-src-frame (sb-dsp-src b) 0 0)
      (aud-src-frame (sb-dsp-src b) (sb-dac-l b) (sb-dac-r b)))
  nil)

(defun dsp-catch-up (b dma now)
  "the DSP's ticks up to the machine's time NOW"
  (declare (type sb b) (type isadma dma) (type u64 now))
  (when (and (> (sb-rate b) 0) (> now (sb-tbase b)))
    (let ((due (floor (* (- now (sb-tbase b)) (sb-rate b)) (sb-hz b))))
      (declare (type u64 due))
      (loop while (< (sb-tdone b) due) do
        (dsp-tick b dma)
        (setf (sb-tdone b) (+ (sb-tdone b) 1)))))
  nil)

(defun dsp-retime (b now)
  "the DSP's ticks counted from NOW (its rate changed, or a transfer starts)"
  (declare (type sb b) (type u64 now))
  (setf (sb-tbase b) now (sb-tdone b) 0)
  (when (> (sb-rate b) 0) (aud-src-rate (sb-dsp-src b) (sb-rate b)))
  nil)

(defun dsp-next (b)
  "the DSP's ticks to its next IRQ (#xFFFFFFFF: none coming)"
  (declare (type sb b))
  (cond ((= (sb-rate b) 0) #xFFFFFFFF)
        ((>= (sb-silence b) 0) (+ (sb-silence b) 1))
        ((and (= (sb-en8 b) 1) (= (sb-pause8 b) 0))
         (let ((f (sb-fmt8 b)) (n (+ (sb-len8 b) 1)))
           (declare (type u32 f) (type s32 n))
           (cond ((and (= (sb-out8 b) 1) (or (= f +f-u8s+) (= f +f-s8s+))) (ash (+ n 1) -1))
                 ((and (= (sb-out8 b) 1) (= f +f-adpcm4+)) (* 2 n))
                 ((and (= (sb-out8 b) 1) (= f +f-adpcm26+)) (* 3 n))
                 ((and (= (sb-out8 b) 1) (= f +f-adpcm2+)) (* 4 n))
                 (t n))))
        ((and (= (sb-en16 b) 1) (= (sb-pause16 b) 0))
         (if (= (sb-stereo16 b) 1) (ash (+ (sb-len16 b) 2) -1) (+ (sb-len16 b) 1)))
        (t #xFFFFFFFF)))

;;; ---- the commands -----------------------------------------------------------------------------------------

(defun dsp-version-word (b)
  (declare (type sb b))
  (case (sb-version b) (1 #x105) (2 #x201) (3 #x300) (4 #x302) (t #x405)))

(defun start8 (b now fmt len auto out)
  "the 8-bit DMA started: FMT, LEN + 1 samples (or bytes of ADPCM), auto-initialised or not, output or input"
  (declare (type sb b) (type u64 now) (type u32 fmt auto out) (type s32 len))
  (setf (sb-en16 b) 0 (sb-en8 b) 1 (sb-fmt8 b) fmt (sb-len8 b) len (sb-autolen8 b) len (sb-auto8 b) auto
        (sb-out8 b) out (sb-pause8 b) 0 (sb-exit8 b) 0 (sb-dacpos b) 0 (sb-leftright b) 0 (sb-silence b) -1)
  (when (= out 0) (sb-refuse b 2 0))
  (dsp-retime b now)
  nil)

(defun start16 (b now signed stereo len auto out)
  (declare (type sb b) (type u64 now) (type u32 signed stereo auto out) (type s32 len))
  (setf (sb-en8 b) 0 (sb-en16 b) 1 (sb-signed16 b) signed (sb-stereo16 b) stereo (sb-len16 b) len
        (sb-autolen16 b) len (sb-auto16 b) auto (sb-out16 b) out (sb-pause16 b) 0 (sb-exit16 b) 0 (sb-silence b) -1)
  (when (= out 0) (sb-refuse b 2 0))
  (dsp-retime b now)
  nil)

(defun start-adpcm (b dma now fmt len auto ref)
  "ADPCM started: with REF its first byte is the reference; the first code byte read at once"
  (declare (type sb b) (type isadma dma) (type u64 now) (type u32 fmt auto ref) (type s32 len))
  (when (= ref 1)
    (let ((v (sb-dma8 b dma)))
      (declare (type u32 v))
      (unless (= v +isadma-none+) (setf (sb-ref b) v)))
    (setf (sb-stp b) 0))
  (start8 b now fmt len auto 1)
  (let ((v (sb-dma8 b dma)))
    (declare (type u32 v))
    (unless (= v +isadma-none+) (setf (sb-dat2 b) v)))
  (setf (sb-len8 b) (- (sb-len8 b) (if (= ref 1) 2 1)))
  nil)

;; "COPYRIGHT (C) CREATIVE TECHNOLOGY LTD, 1992." ([86BOX]), the SB16's answer to E3h
(defparameter *sb-copyright*
  (make-array 44 :element-type '(unsigned-byte 8)
                 :initial-contents '(67 79 80 89 82 73 71 72 84 32 40 67 41 32 67 82 69 65 84 73 86 69 32 84 69 67 72 78 79 76 79 71 89 32 76 84 68 44 32 49 57 57 50 46)))
(declaim (type (simple-array (unsigned-byte 8) (44)) *sb-copyright*))

;;; ---- the command set ------------------------------------------------------------------------------------
;;; A command byte and its parameter bytes, a 16-bit one the low byte first (41h's and 42h's rate the high one).

(defun sb-time-constant (b now tc)
  (declare (type sb b) (type u64 now) (type u32 tc))
  (setf (sb-rate b) (floor 1000000 (- 256 tc)))
  (dsp-retime b now))

(defun sb-silent (b now len)
  (declare (type sb b) (type u64 now) (type u32 len))
  (setf (sb-silence b) len)
  (dsp-retime b now))

(defcommands sb-dsp
  :width 8 :order :le :state (sb b) :with ((dma isadma) (now u64) (prev u32) (prev-n u32)) :items ((k) (aref (sb-args b) (- k 1)))
  :word (sb-cmd b) :left (sb-need b) :at (sb-nargs b) :item byte
  :unknown ((sb-dsp-refused b 0 insn))
  :done ((when (= (sb-nargs b) +sb-refused-byte+) (setf (sb-cmd b) prev (sb-nargs b) prev-n)))
  :doc "the Sound Blaster's DSP commands")

;; A refused byte is no command: the last one and its count of parameters stand. They are put back only once the take
;; is over (:done), which runs the command of SB-CMD when nothing is waited for.
(defconstant +sb-refused-byte+ 255)     ; in SB-NARGS from the refusal to :done

(defun sb-dsp-refused (b why byte)
  (declare (type sb b) (type u32 why) (type u8 byte))
  (setf (sb-nargs b) +sb-refused-byte+)
  (sb-refuse b why byte))

;; a command that the DSP has from version SINCE on; before it the byte is refused, and takes nothing
(defmacro sb-since (since name opcode operands (&rest options) &body body)
  `(progn
     (definsn sb-dsp ,name ,(format nil "~A ~A" opcode operands)
       ,@options (:when (>= (sb-version b) ,since))
       ,@body)
     (definsn sb-dsp ,(intern (format nil "~A-REFUSED" name)) ,opcode (:doc "not in this model's DSP")
       (sb-dsp-refused b 1 insn))))

;; all models
(definsn sb-dsp direct-dac "00010000 v:8" (:doc "10h: V is the output until the next") (put-mono b (u8-s16 v)))
(definsn sb-dsp dma-8 "00010100 length:16" (:doc "14h: 8-bit single-cycle DMA, LENGTH + 1 bytes")
  (start8 b now +f-u8+ length 0 1))
(definsn sb-dsp dma-8-input "00100100 length:16" (:doc "24h") (start8 b now +f-u8+ length 0 0))
(definsn sb-dsp adpcm-4 "0111010 ref:1 length:16" (:doc "74h, 75h: with REF a reference byte first")
  (start-adpcm b dma now +f-adpcm4+ length 0 ref))
(definsn sb-dsp adpcm-26 "0111011 ref:1 length:16" (:doc "76h, 77h") (start-adpcm b dma now +f-adpcm26+ length 0 ref))
(definsn sb-dsp adpcm-2 "0001011 ref:1 length:16" (:doc "16h, 17h") (start-adpcm b dma now +f-adpcm2+ length 0 ref))
(definsn sb-dsp direct-adc "00100000" (:doc "20h") (rq-put b #x80))
(definsn sb-dsp midi-write "00111000 v:8" (:doc "38h: a byte out of the MPU's MIDI path") (midi-out b v))
(definsn sb-dsp time-constant "01000000 tc:8" (:doc "40h: 1000000 / (256 - TC) Hz") (sb-time-constant b now tc))
(definsn sb-dsp silence "10000000 length:16" (:doc "80h: silence for LENGTH + 1 samples, then the 8-bit IRQ")
  (sb-silent b now length))
(definsn sb-dsp pause-8 "11010000" (:doc "D0h") (setf (sb-pause8 b) 1))
(definsn sb-dsp continue-8 "11010100" (:doc "D4h") (setf (sb-pause8 b) 0))
(definsn sb-dsp speaker-on "11010001" (:doc "D1h") (setf (sb-speaker b) 1))
(definsn sb-dsp speaker-off "11010011" (:doc "D3h") (setf (sb-speaker b) 0))
(definsn sb-dsp speaker-status "11011000" (:doc "D8h") (rq-put b (if (= (sb-speaker b) 1) #xFF 0)))
(definsn sb-dsp exit-auto-8 "11011010" (:doc "DAh: the 8-bit auto-initialised DMA ends with its block")
  (setf (sb-exit8 b) 1))
(definsn sb-dsp identify "11100000 v:8" (:doc "E0h: V's complement") (rq-put b (logxor v #xFF)))
(definsn sb-dsp version "11100001" (:doc "E1h: two bytes")
  (let ((w (dsp-version-word b))) (declare (type u32 w)) (rq-put b (ash w -8)) (rq-put b (logand w #xFF))))
(definsn sb-dsp write-test "11100100 v:8" (:doc "E4h") (setf (sb-test b) v))
(definsn sb-dsp read-test "11101000" (:doc "E8h") (rq-put b (sb-test b)))
(definsn sb-dsp irq-8 "11110010" (:doc "F2h") (setf (sb-irq8 b) 1))

;; from the SB 2.0 on
(sb-since +sb-v2+ block-size "01001000" "length:16" ((:doc "48h: the auto-initialised block's size - 1"))
  (setf (sb-block b) length))
(sb-since +sb-v2+ dma-8-auto "00011100" "" ((:doc "1Ch")) (start8 b now +f-u8+ (sb-block b) 1 1))
(sb-since +sb-v2+ dma-8-high-auto "10010000" "" ((:doc "90h")) (start8 b now +f-u8+ (sb-block b) 1 1))
(sb-since +sb-v2+ dma-8-high "10010001" "" ((:doc "91h")) (start8 b now +f-u8+ (sb-block b) 0 1))
(sb-since +sb-v2+ input-auto "00101100" "" ((:doc "2Ch")) (start8 b now +f-u8+ (sb-block b) 1 0))
(sb-since +sb-v2+ input-high-auto "10011000" "" ((:doc "98h")) (start8 b now +f-u8+ (sb-block b) 1 0))
(sb-since +sb-v2+ input-high "10011001" "" ((:doc "99h")) (start8 b now +f-u8+ (sb-block b) 0 0))
(sb-since +sb-v2+ adpcm-4-auto "01111101" "" ((:doc "7Dh")) (start-adpcm b dma now +f-adpcm4+ (sb-block b) 1 1))
(sb-since +sb-v2+ adpcm-26-auto "01111111" "" ((:doc "7Fh")) (start-adpcm b dma now +f-adpcm26+ (sb-block b) 1 1))
(sb-since +sb-v2+ adpcm-2-auto "00011111" "" ((:doc "1Fh")) (start-adpcm b dma now +f-adpcm2+ (sb-block b) 1 1))

;; the SB16's
(sb-since +sb-16+ output-rate "01000001" "hi:8 lo:8" ((:doc "41h: the output rate in Hz"))
  (setf (sb-rate b) (max 5000 (min 45000 (logior (ash hi 8) lo))))
  (dsp-retime b now))
(sb-since +sb-16+ input-rate "01000010" "hi:8 lo:8" ((:doc "42h: the input rate; there is no input device"))
  nil)
(sb-since +sb-16+ dma-16 "1011 in:1 auto:1 --" "-- stereo:1 signed:1 ---- length:16"
    ((:doc "Bxh: 16-bit DMA on the 16-bit channel, LENGTH + 1 samples (a stereo frame is two)"))
  (start16 b now signed stereo length auto (- 1 in)))
(sb-since +sb-16+ dma-8-16 "1100 in:1 auto:1 --" "-- stereo:1 signed:1 ---- length:16" ((:doc "Cxh: 8-bit DMA"))
  (start8 b now (+ (if (= signed 1) 1 0) (if (= stereo 1) 2 0)) length auto (- 1 in)))
(sb-since +sb-16+ pause-16 "11010101" "" ((:doc "D5h")) (setf (sb-pause16 b) 1))
(sb-since +sb-16+ continue-16 "11010110" "" ((:doc "D6h")) (setf (sb-pause16 b) 0))
(sb-since +sb-16+ exit-auto-16 "11011001" "" ((:doc "D9h")) (setf (sb-exit16 b) 1))
(sb-since +sb-16+ continue-auto-8 "01000101" "" ((:doc "45h")) (setf (sb-exit8 b) 0))
(sb-since +sb-16+ continue-auto-16 "01000111" "" ((:doc "47h")) (setf (sb-exit16 b) 0))
(sb-since +sb-16+ copyright "11100011" "" ((:doc "E3h: the copyright string, then 0"))
  (dotimes (k 44) (rq-put b (aref *sb-copyright* k)))
  (rq-put b 0))
(sb-since +sb-16+ irq-16 "11110011" "" ((:doc "F3h")) (setf (sb-irq16 b) 1))
(define-commands sb-dsp :take sb-dsp-take)

(defun dsp-reset (b)
  "the DSP's reset: transfers stopped, the queue emptied, AAh to read"
  (declare (type sb b))
  (setf (sb-en8 b) 0 (sb-en16 b) 0 (sb-silence b) -1 (sb-rhead b) 0 (sb-rn b) 0 (sb-need b) 0 (sb-nargs b) 0
        (sb-irq8 b) 0 (sb-irq16 b) 0 (sb-speaker b) (if (= (sb-version b) +sb-16+) 1 0) (sb-dac-l b) 0 (sb-dac-r b) 0
        (sb-block b) 2047 (sb-ref b) #x80 (sb-stp b) 0)
  (rq-put b #xAA)
  nil)

(defun dsp-write (b dma now v)
  "a byte V written to 2xCh: a command or its next parameter"
  (declare (type sb b) (type isadma dma) (type u64 now) (type u32 v))
  (sb-dsp-take b dma now (sb-cmd b) (sb-nargs b) (logand v #xFF))
  nil)
