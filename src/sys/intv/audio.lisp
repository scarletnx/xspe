;;;; audio.lisp - General Instrument AY-3-8914 PSG (Master + ECS) resampled to 48 kHz f32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mattel's AY-3-8914 register map differs from the AY-3-8910 ([GI-AY8914], [MAME]):
;;;;   00h, 01h, 02h: Tone Period Low  (Ch A, B, C; 8 bits)
;;;;   03h:           Envelope Period Low (8 bits)
;;;;   04h, 05h, 06h: Tone Period High (Ch A, B, C; 4 bits)
;;;;   07h:           Envelope Period High (8 bits)
;;;;   08h:           Mixer Control (bits 0..2 tone off, 3..5 noise off, 6..7 Port A/B dir)
;;;;   09h:           Noise Period (5 bits)
;;;;   0Ah:           Envelope Shape (4 bits: CONT, ATT, ALT, HOLD; write restarts env)
;;;;   0Bh, 0Ch, 0Dh: Channel A, B, C Amplitude (6 bits: 3..0 fixed level; 5..4 env shift:
;;;;                  00=fixed, 01=env>>2, 10=env>>1, 11=env)
;;;;   0Eh, 0Fh:      I/O Ports A and B (Right and Left hand controllers on Master PSG)
;;;;
;;;; Clocked at 2 * CP1610 clock (1.789773 MHz NTSC / 2.0 MHz PAL), internal divider 16
;;;; = CP1610 clock / 8 per PSG step. Chip 0 = Master (01F0h-01FFh), Chip 1 = ECS (00F0h-00FFh).

(in-package :sys.intv)

(declaim (type (simple-array u8 (32)) *ay14-regs*)
         (type (simple-array u16 (6)) *ay14-cnt*)
         (type (simple-array u8 (6)) *ay14-out*)
         (type (simple-array u8 (2)) *ay14-noise-cnt* *ay14-noise-out*
               *ay14-env-step* *ay14-env-att* *ay14-env-hbit* *ay14-env-alt*
               *ay14-env-cont* *ay14-env-hold* *ay14-port-a-in* *ay14-port-b-in*)
         (type (simple-array u32 (2)) *ay14-env-cnt* *ay14-noise-lfsr*)
         (type (simple-array s16 (16)) *ay14-vol-tab*)
         (type u64 *ay14-writes*))

(defparameter *ay14-regs* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *ay14-cnt* (make-array 6 :element-type 'u16 :initial-element 0))
(defparameter *ay14-out* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *ay14-noise-cnt* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ay14-noise-out* (make-array 2 :element-type 'u8 :initial-element 1))
(defparameter *ay14-noise-lfsr* (make-array 2 :element-type 'u32 :initial-element 1))
(defparameter *ay14-env-cnt* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *ay14-env-step* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ay14-env-att* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ay14-env-hbit* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ay14-env-alt* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ay14-env-cont* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ay14-env-hold* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ay14-port-a-in* (make-array 2 :element-type 'u8 :initial-element #xFF))
(defparameter *ay14-port-b-in* (make-array 2 :element-type 'u8 :initial-element #xFF))
(defparameter *ay14-writes* 0)

;; Logarithmic 4-bit AY-3-8914 DAC curve (max 2730 per channel, 6 ch <= 16380)
(defparameter *ay14-vol-tab*
  (make-array 16 :element-type 's16
              :initial-contents '(0 24 35 50 74 107 154 226
                                  318 467 661 936 1327 1878 2280 2730)))

(defun ay14-reset ()
  "reset both Master (chip 0) and ECS (chip 1) AY-3-8914 PSG state"
  (dotimes (i 32) (setf (aref *ay14-regs* i) 0))
  (dotimes (i 6) (setf (aref *ay14-cnt* i) 0 (aref *ay14-out* i) 0))
  (dotimes (c 2)
    (setf (aref *ay14-noise-cnt* c) 0
          (aref *ay14-noise-out* c) 1
          (aref *ay14-noise-lfsr* c) 1
          (aref *ay14-env-cnt* c) 0
          (aref *ay14-env-step* c) 0
          (aref *ay14-env-att* c) 0
          (aref *ay14-env-hbit* c) 0
          (aref *ay14-env-alt* c) 0
          (aref *ay14-env-cont* c) 0
          (aref *ay14-env-hold* c) 0
          (aref *ay14-port-a-in* c) #xFF
          (aref *ay14-port-b-in* c) #xFF))
  (setq *ay14-writes* 0)
  nil)

(defun ay14-set-ports (chip port-a port-b)
  "set external active-low input pins on Port A (Right) and Port B (Left) of CHIP (0=Master, 1=ECS)"
  (declare (type u8 chip port-a port-b))
  (let ((c (logand chip 1)))
    (declare (type u8 c))
    (setf (aref *ay14-port-a-in* c) port-a
          (aref *ay14-port-b-in* c) port-b))
  nil)

(defun ay14-start-env (chip shape)
  "restart envelope generator of CHIP (0..1) on write to register 0Ah"
  (declare (type u8 chip shape))
  (let ((att (if (logbitp 2 shape) 1 0)))
    (declare (type u8 att))
    (setf (aref *ay14-env-cnt* chip) 0
          (aref *ay14-env-hold* chip) 0
          (aref *ay14-env-cont* chip) (if (logbitp 3 shape) 1 0)
          (aref *ay14-env-att* chip) att
          (aref *ay14-env-alt* chip) (if (logbitp 1 shape) 1 0)
          (aref *ay14-env-hbit* chip) (if (logbitp 0 shape) 1 0)
          (aref *ay14-env-step* chip) (if (= att 1) 0 15)))
  nil)

(defun ay14-write (chip reg val)
  "write masked byte VAL into AY-3-8914 register REG (0..15) of CHIP (0=Master, 1=ECS)"
  (declare (type u8 chip reg) (type u16 val))
  (let* ((c (logand chip 1))
         (r (logand reg #x0F))
         (b (logand val #xFF))
         (idx (+ (ash c 4) r))
         (m (case r
              ((4 5 6 10) (logand b #x0F))
              (9 (logand b #x1F))
              ((11 12 13) (logand b #x3F))
              (t b))))
    (declare (type u8 c r b idx m))
    (setf (aref *ay14-regs* idx) m)
    (setq *ay14-writes* (wrap 64 (+ *ay14-writes* 1)))
    (when (= r 10)
      (ay14-start-env c m)))
  nil)

(defun ay14-read (chip reg)
  "read AY-3-8914 register REG (0..15) of CHIP (0=Master, 1=ECS); ports A/B return input pins when dir=0"
  (declare (type u8 chip reg))
  (let* ((c (logand chip 1))
         (r (logand reg #x0F))
         (base (ash c 4))
         (mixer (aref *ay14-regs* (+ base 8))))
    (declare (type u8 c r base mixer))
    (cond
      ((= r 14) (if (logbitp 6 mixer) (aref *ay14-regs* (+ base 14)) (aref *ay14-port-a-in* c)))
      ((= r 15) (if (logbitp 7 mixer) (aref *ay14-regs* (+ base 15)) (aref *ay14-port-b-in* c)))
      (t (aref *ay14-regs* (+ base r))))))

(defun ay14-tone-period (ch)
  (declare (type u32 ch))
  (let* ((c (if (< ch 3) 0 1))
         (k (if (< ch 3) ch (- ch 3)))
         (base (ash c 4))
         (p (logior (aref *ay14-regs* (+ base k))
                    (ash (logand (aref *ay14-regs* (+ base 4 k)) #x0F) 8))))
    (declare (type u32 c k base p))
    (if (= p 0) 1 p)))

(defun ay14-chan-vol (ch)
  "resolve 4-bit DAC level for channel CH (0..5), applying AY-3-8914 bits 5..4 envelope scaling"
  (declare (type u32 ch))
  (let* ((c (if (< ch 3) 0 1))
         (k (if (< ch 3) ch (- ch 3)))
         (base (ash c 4))
         (amp (aref *ay14-regs* (+ base 11 k)))
         (mode (logand (ash amp -4) 3))
         (lvl (case mode
                (0 (logand amp #x0F))
                (1 (ash (aref *ay14-env-step* c) -2))
                (2 (ash (aref *ay14-env-step* c) -1))
                (t (aref *ay14-env-step* c)))))
    (declare (type u32 c k base) (type u8 amp mode lvl))
    (aref *ay14-vol-tab* lvl)))

(defvoice ay14-tone (ch 6)
  (:every (ay14-tone-period ch) :up (aref *ay14-cnt* ch))
  (:toggle (aref *ay14-out* ch))
  (:on-off (let* ((c (if (< ch 3) 0 1))
                  (k (if (< ch 3) ch (- ch 3)))
                  (mix (aref *ay14-regs* (+ (ash c 4) 8))))
             (declare (type u32 c k) (type u8 mix))
             (and (or (logbitp k mix) (= (aref *ay14-out* ch) 1))
                  (or (logbitp (+ k 3) mix) (= (aref *ay14-noise-out* c) 1))))
           (ay14-chan-vol ch)))

(defvoice ay14-noise (c 2)
  (:every (* 2 (max 1 (logand (aref *ay14-regs* (+ (ash c 4) 9)) #x1F))) :up (aref *ay14-noise-cnt* c))
  (:shift (aref *ay14-noise-lfsr* c) :right 17
          (logand (logxor (aref *ay14-noise-lfsr* c) (ash (aref *ay14-noise-lfsr* c) -3)) 1))
  (:set (aref *ay14-noise-out* c) (logand (aref *ay14-noise-lfsr* c) 1)))

(defvoice ay14-env (c 2)
  (:while (= (aref *ay14-env-hold* c) 0))
  (:every (max 1 (* 2 (logior (aref *ay14-regs* (+ (ash c 4) 3))
                              (ash (aref *ay14-regs* (+ (ash c 4) 7)) 8))))
          :up (aref *ay14-env-cnt* c))
  (:ramp (aref *ay14-env-step* c) 0 15 :up (aref *ay14-env-att* c) :stopped (aref *ay14-env-hold* c)
         ((= (aref *ay14-env-cont* c) 0) 0)
         ((and (= (aref *ay14-env-hbit* c) 1) (= (aref *ay14-env-alt* c) 1)) :start)
         ((= (aref *ay14-env-hbit* c) 1) :stay)
         ((= (aref *ay14-env-alt* c) 1) :turn)
         (t :again)))

(defsoundchip ay8914 :divider 8 :reset (ay14-reset) :step (ay14-step) :out ((ay14-sample))
  :voices (ay14-tone ay14-noise ay14-env))

(define-machine-sound intv-audio
  (:clock 894886 ((machine-model-has intv :pal) 1000000))
  (:chips (psg ay8914))
  (:frames 48000 :at psg)
  (:full 16384))
