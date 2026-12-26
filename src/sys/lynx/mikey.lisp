;;;; mikey.lisp - Atari Lynx Mikey (FD00h-FDFFh): 160x102 LCD DMA, 8 timers, 4-ch LFSR audio, UART.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/mame/atari/lynx.cpp, src/devices/sound/lynx.cpp]:
;;;;   - 8 cascaded timers TIM0-TIM7 (FD00h-FD1Fh): 1/2/4/8/16/32/64 us clocks or linked cascade
;;;;     (TIM0->TIM2->TIM4 for HBlank/VBlank/UART; TIM1->TIM3->TIM5->TIM7)
;;;;   - 4-channel 12-bit LFSR audio (FD20h-FD3Fh) with backup, feedback taps, and integrate mode;
;;;;     Lynx II stereo attenuation (FD40h-FD43h), panning (FD44h), and mute (FD50h) -> 48 kHz stereo f32
;;;;   - 160x102 12-bit RGB444 LCD controller (GREEN0-15 FDA0h-FDAFh, BLUERED0-15 FDB0h-FDBFh, DISPADR)
;;;;   - ComLynx UART (FD8Ch-FD8Dh), Interrupts (FD80h-FD81h), Cart shifter (FD87h/FD8Bh)

(in-package :sys.lynx)

;;; ---- Timers, Audio, Video, UART & IRQ State ----------------------------------------------------

(declaim (type (simple-array u8 (8)) *tim-bkup* *tim-ctla* *tim-cnt* *tim-ctlb*)
         (type (simple-array u16 (8)) *tim-div*)
         (type (simple-array u8 (4)) *aud-vol* *aud-fb* *aud-bkup* *aud-ctrl* *aud-cnt* *aud-other* *aud-atten*)
         (type (simple-array s8 (4)) *aud-out*)
         (type (simple-array u16 (4)) *aud-shift* *aud-div*)
         (type (simple-array u8 (16)) *pal-g* *pal-br*)
         (type u8 *mikey-irq* *mpan* *mstereo* *sysctl1* *iodir* *iodat*
               *serctl* *serdat* *dispctl* *pbkup* *audio-on*)
         (type u16 *dispadr*)
         (type u64 *audio-samples* *audio-nonzero* *snd-phase-acc*))

(defparameter *tim-bkup*  (make-array 8 :element-type 'u8  :initial-element 0))
(defparameter *tim-ctla*  (make-array 8 :element-type 'u8  :initial-element 0))
(defparameter *tim-cnt*   (make-array 8 :element-type 'u8  :initial-element 0))
(defparameter *tim-ctlb*  (make-array 8 :element-type 'u8  :initial-element 0))
(defparameter *tim-div*   (make-array 8 :element-type 'u16 :initial-element 0))
(defparameter *aud-vol*   (make-array 4 :element-type 'u8  :initial-element 0))
(defparameter *aud-fb*    (make-array 4 :element-type 'u8  :initial-element 0))
(defparameter *aud-out*   (make-array 4 :element-type 's8  :initial-element 0))
(defparameter *aud-shift* (make-array 4 :element-type 'u16 :initial-element 0))
(defparameter *aud-bkup*  (make-array 4 :element-type 'u8  :initial-element 0))
(defparameter *aud-ctrl*  (make-array 4 :element-type 'u8  :initial-element 0))
(defparameter *aud-cnt*   (make-array 4 :element-type 'u8  :initial-element 0))
(defparameter *aud-other* (make-array 4 :element-type 'u8  :initial-element 0))
(defparameter *aud-div*   (make-array 4 :element-type 'u16 :initial-element 0))
(defparameter *aud-atten* (make-array 4 :element-type 'u8  :initial-element #xFF))
(defparameter *pal-g*     (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *pal-br*    (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *mikey-irq* 0)
(defparameter *mpan* 0)
(defparameter *mstereo* 0)
(defparameter *sysctl1* 0)
(defparameter *iodir* 0)
(defparameter *iodat* #x10)
(defparameter *serctl* #xA0)            ; TX empty + TX ready
(defparameter *serdat* 0)
(defparameter *dispctl* 0)
(defparameter *pbkup* 0)
(defparameter *dispadr* #x2000)
(defparameter *audio-on* 1)
(defparameter *audio-samples* 0)
(defparameter *audio-nonzero* 0)
(defparameter *snd-phase-acc* 0)

;; Cartridge address shift-register hook (defined in bus.lisp)
(declaim (notinline cart-shift-clock))
(defun cart-shift-clock (bit) (declare (type u8 bit) (ignorable bit)) nil)

(define-sound-out lynx-sound-out (:rate 48000) (:full 16384))

(defun mikey-update-irq ()
  (setf (m6502-irq *cpu*) (if (/= *mikey-irq* 0) 1 0))
  nil)

(defun mikey-reset ()
  (lynx-sound-out-reset)
  (dotimes (i 8)
    (setf (aref *tim-bkup* i) 0 (aref *tim-ctla* i) 0
          (aref *tim-cnt* i) 0  (aref *tim-ctlb* i) 0 (aref *tim-div* i) 0))
  (dotimes (i 4)
    (setf (aref *aud-vol* i) 0 (aref *aud-fb* i) 0 (aref *aud-out* i) 0
          (aref *aud-shift* i) 0 (aref *aud-bkup* i) 0 (aref *aud-ctrl* i) 0
          (aref *aud-cnt* i) 0 (aref *aud-other* i) 0 (aref *aud-div* i) 0
          (aref *aud-atten* i) #xFF))
  (dotimes (i 16)
    (setf (aref *pal-g* i) 0 (aref *pal-br* i) 0))
  (setq *mikey-irq* 0 *mpan* 0 *mstereo* 0 *sysctl1* 0 *iodir* 0 *iodat* #x10
        *serctl* #xA0 *serdat* 0 *dispctl* 0 *pbkup* 0 *dispadr* #x2000
        *audio-samples* 0 *audio-nonzero* 0 *snd-phase-acc* 0)
  (dotimes (i (* +screen-w+ +screen-h+))
    (mem-write 32 (+ +screen+ (* i 4)) 0 :le))
  (mikey-update-irq)
  nil)

;;; ---- 8 Cascaded Timers (TIM0-TIM7) [MAME lynx.cpp] ---------------------------------------------

(defun mikey-clock-period (clk)
  "Convert 3-bit timer clock selector (0..6 = 1..64 us) to 4 MHz CPU cycles (4..256)."
  (declare (type u8 clk))
  (ash 4 (min 6 clk)))

(defun mikey-timer-borrow (idx)
  "Handle underflow/borrow of timer IDX (0..7), reloading and firing IRQ / linked child."
  (declare (type u8 idx))
  (let ((ctla (aref *tim-ctla* idx)))
    (declare (type u8 ctla))
    (setf (aref *tim-ctlb* idx) (logior (aref *tim-ctlb* idx) #x09)) ; timer done + borrow out
    (if (logbitp 5 ctla)
        (setf (aref *tim-cnt* idx) (aref *tim-bkup* idx))
        (setf (aref *tim-cnt* idx) 0))
    (when (logbitp 7 ctla)
      (setq *mikey-irq* (logior *mikey-irq* (wrap 8 (ash 1 idx))))
      (mikey-update-irq))
    ;; Cascade links: 0->2, 2->4, 1->3, 3->5, 5->7 [MAME lynx.cpp]
    (let ((child (case idx (0 2) (2 4) (1 3) (3 5) (5 7) (t #xFF))))
      (declare (type u8 child))
      (when (and (< child 8)
                 (logbitp 4 (aref *tim-ctla* child))
                 (= (logand (aref *tim-ctla* child) 7) 7))
        (if (= (aref *tim-cnt* child) 0)
            (mikey-timer-borrow child)
            (setf (aref *tim-cnt* child) (- (aref *tim-cnt* child) 1))))))
  nil)

;;; ---- 4-Channel 12-Bit LFSR Audio + Lynx II Stereo Panning [MAME sound/lynx.cpp] ----------------

(defun mikey-audio-clock-ch (ch)
  "Advance audio channel CH LFSR by one borrow event: compute 12-bit feedback & update DAC output."
  (declare (type u8 ch))
  (let* ((ctrl (aref *aud-ctrl* ch))
         (fb-reg (aref *aud-fb* ch))
         (sh (aref *aud-shift* ch))
         ;; 12-bit tap mask: bits 5:0 from fb-reg[5:0], bit 7 from ctrl[7], bits 11:10 from fb-reg[7:6]
         (taps (logior (logand fb-reg #x3F)
                       (ash (logand (ash ctrl -7) 1) 7)
                       (ash (logand (ash fb-reg -6) 3) 10)))
         (par (logand (popcnt 16 (logand sh taps)) 1))
         (in-bit (logxor 1 par))
         (nsh (logand (logior (ash sh 1) in-bit) #xFFF))
         (vol (sext 8 (aref *aud-vol* ch))))
    (declare (type u8 ctrl fb-reg par in-bit) (type u16 sh taps nsh) (type s32 vol))
    (setf (aref *aud-shift* ch) nsh)
    (if (logbitp 5 ctrl)
        ;; Integrate mode: add/subtract volume clamped to [-128, 127]
        (let* ((cur (the s32 (aref *aud-out* ch)))
               (nxt (max -128 (min 127 (if (= in-bit 1) (+ cur vol) (- cur vol))))))
          (declare (type s32 cur nxt))
          (setf (aref *aud-out* ch) nxt))
        ;; Normal mode: +/- volume
        (setf (aref *aud-out* ch) (max -128 (min 127 (if (= in-bit 1) vol (- vol)))))))
  nil)

(defun mikey-audio-emit-sample ()
  "Mix all 4 Mikey audio channels (mono on Lynx I, stereo panning on Lynx II) to 48 kHz stereo f32."
  (let ((left 0) (right 0)
        (stereo-p (machine-model-has lynx :stereo-audio)))
    (declare (type s32 left right))
    (dotimes (ch 4)
      (let ((s (* (the s32 (aref *aud-out* ch)) 24)))
        (declare (type s32 s))
        (if stereo-p
            (let* ((mute-l (logbitp (+ ch 4) *mstereo*))
                   (mute-r (logbitp ch *mstereo*))
                   (att (aref *aud-atten* ch))
                   (al (if (logbitp (+ ch 4) *mpan*) (ash att -4) 15))
                   (ar (if (logbitp ch *mpan*) (logand att #x0F) 15)))
              (declare (type u8 att al ar))
              (unless mute-l (setq left (+ left (ash (* s al) -4))))
              (unless mute-r (setq right (+ right (ash (* s ar) -4)))))
            (setq left (+ left s) right (+ right s)))))
    (setq *audio-samples* (+ *audio-samples* 1))
    (when (or (/= left 0) (/= right 0))
      (setq *audio-nonzero* (+ *audio-nonzero* 1)))
    (when (= *audio-on* 1)
      (lynx-sound-out left right)))
  nil)

(defun mikey-tick-cycle ()
  "Advance Mikey timers, 4-ch LFSR audio, and 48 kHz mixer by one 4 MHz 65SC02 CPU cycle."
  ;; Tick unlinked timers (0..7)
  (dotimes (i 8)
    (let* ((ctla (aref *tim-ctla* i))
           (clk (logand ctla 7)))
      (declare (type u8 ctla clk))
      (when (and (logbitp 4 ctla) (< clk 7))
        (let ((d (+ (aref *tim-div* i) 1))
              (lim (mikey-clock-period clk)))
          (declare (type u16 d lim))
          (if (>= d lim)
              (progn
                (setf (aref *tim-div* i) 0)
                (if (= (aref *tim-cnt* i) 0)
                    (mikey-timer-borrow i)
                    (setf (aref *tim-cnt* i) (- (aref *tim-cnt* i) 1))))
              (setf (aref *tim-div* i) d))))))
  ;; Tick 4 audio channels
  (dotimes (ch 4)
    (let* ((ctrl (aref *aud-ctrl* ch))
           (clk (logand ctrl 7)))
      (declare (type u8 ctrl clk))
      (when (and (logbitp 3 ctrl) (< clk 7))
        (let ((d (+ (aref *aud-div* ch) 1))
              (lim (mikey-clock-period clk)))
          (declare (type u16 d lim))
          (if (>= d lim)
              (progn
                (setf (aref *aud-div* ch) 0)
                (if (= (aref *aud-cnt* ch) 0)
                    (progn
                      (when (logbitp 4 ctrl)
                        (setf (aref *aud-cnt* ch) (aref *aud-bkup* ch)))
                      (mikey-audio-clock-ch ch))
                    (setf (aref *aud-cnt* ch) (- (aref *aud-cnt* ch) 1))))
              (setf (aref *aud-div* ch) d))))))
  ;; 48 kHz audio output resampler
  (setq *snd-phase-acc* (+ *snd-phase-acc* 48000))
  (loop while (>= *snd-phase-acc* +cpu-hz+) do
    (setq *snd-phase-acc* (- *snd-phase-acc* +cpu-hz+))
    (mikey-audio-emit-sample))
  nil)

;;; ---- 160x102 12-Bit RGB444 LCD Controller DMA Scan-Out -----------------------------------------

(defun mikey-pal-rgb (idx)
  "Resolve 4-bit colour index IDX (0..15) via GREEN0-15 (FDA0h) & BLUERED0-15 (FDB0h) to RGB888."
  (declare (type u8 idx))
  (let* ((i (logand idx #x0F))
         (g (logand (aref *pal-g* i) #x0F))
         (br (aref *pal-br* i))
         (b (ash br -4))
         (r (logand br #x0F)))
    (declare (type u8 i g br b r))
    (logior (ash (logior (ash r 4) r) 16)
            (ash (logior (ash g 4) g) 8)
            (logior (ash b 4) b))))

(defun mikey-render-frame ()
  "DMA scan-out 160x102 4bpp framebuffer at DISPADR (80 bytes/line) using Mikey 12-bit palette."
  (let ((dma-en (logbitp 2 *dispctl*))
        (flip-p (logbitp 3 *dispctl*)))
    (dotimes (y +screen-h+)
      (let ((sy (if flip-p (- (- +screen-h+ 1) y) y)))
        (declare (type u32 sy))
        (dotimes (x +screen-w+)
          (let ((rgb 0))
            (declare (type u32 rgb))
            (when dma-en
              (let* ((sx (if flip-p (- (- +screen-w+ 1) x) x))
                     (ea (wrap 16 (+ *dispadr* (* sy 80) (ash sx -1))))
                     (b (mem-read 8 (+ +ram+ ea)))
                     (pen (if (= (logand sx 1) 0) (ash b -4) (logand b #x0F))))
                (declare (type u32 sx) (type u16 ea) (type u8 b pen))
                (setq rgb (mikey-pal-rgb pen))))
            (mem-write 32 (+ +screen+ (* 4 (+ x (* y +screen-w+)))) rgb :le))))))
  nil)

;;; ---- Mikey Register Read/Write (FD00h-FDFFh) ---------------------------------------------------

(defun mikey-read8 (off)
  (declare (type u8 off))
  (cond
    ;; TIM0..TIM7 (FD00h-FD1Fh)
    ((< off #x20)
     (let ((idx (ash off -2)) (sub (logand off 3)))
       (declare (type u8 idx sub))
       (case sub
         (0 (aref *tim-bkup* idx))
         (1 (aref *tim-ctla* idx))
         (2 (aref *tim-cnt* idx))
         (t (aref *tim-ctlb* idx)))))
    ;; Audio CH0..CH3 (FD20h-FD3Fh)
    ((< off #x40)
     (let ((ch (ash (- off #x20) -3)) (sub (logand off 7)))
       (declare (type u8 ch sub))
       (case sub
         (0 (aref *aud-vol* ch))
         (1 (aref *aud-fb* ch))
         (2 (wrap 8 (aref *aud-out* ch)))
         (3 (wrap 8 (aref *aud-shift* ch)))
         (4 (aref *aud-bkup* ch))
         (5 (aref *aud-ctrl* ch))
         (6 (aref *aud-cnt* ch))
         (t (logior (ash (logand (ash (aref *aud-shift* ch) -8) #x0F) 4)
                    (logand (aref *aud-other* ch) #x0F))))))
    ;; Lynx II attenuation (FD40h-FD43h)
    ((and (>= off #x40) (<= off #x43)) (aref *aud-atten* (- off #x40)))
    ;; Palette readback (FDA0h-FDBFh)
    ((and (>= off #xA0) (<= off #xAF)) (aref *pal-g* (- off #xA0)))
    ((and (>= off #xB0) (<= off #xBF)) (aref *pal-br* (- off #xB0)))
    (t
     (case off
       (#x44 *mpan*) (#x50 *mstereo*)
       (#x80 *mikey-irq*) (#x81 *mikey-irq*)
       (#x84 #x01) (#x85 #x01)          ; MAGRDY0/1
       (#x86 #x00) (#x87 *sysctl1*)
       (#x8A *iodir*) (#x8B *iodat*)
       (#x8C *serctl*) (#x8D *serdat*)
       (#x92 *dispctl*) (#x93 *pbkup*)
       (#x94 (wrap 8 *dispadr*)) (#x95 (wrap 8 (ash *dispadr* -8)))
       (otherwise #xFF)))))

(defun mikey-write8 (off v)
  (declare (type u8 off v))
  (cond
    ;; TIM0..TIM7 (FD00h-FD1Fh)
    ((< off #x20)
     (let ((idx (ash off -2)) (sub (logand off 3)))
       (declare (type u8 idx sub))
       (case sub
         (0 (setf (aref *tim-bkup* idx) v))
         (1 (setf (aref *tim-ctla* idx) v)
            (when (logbitp 6 v)
              (setf (aref *tim-ctlb* idx) (logandc2 (aref *tim-ctlb* idx) #x08))))
         (2 (setf (aref *tim-cnt* idx) v))
         (t (setf (aref *tim-ctlb* idx) v)))))
    ;; Audio CH0..CH3 (FD20h-FD3Fh)
    ((< off #x40)
     (let ((ch (ash (- off #x20) -3)) (sub (logand off 7)))
       (declare (type u8 ch sub))
       (case sub
         (0 (setf (aref *aud-vol* ch) v))
         (1 (setf (aref *aud-fb* ch) v))
         (2 (setf (aref *aud-out* ch) (sext 8 v)))
         (3 (setf (aref *aud-shift* ch) (logior (logand (aref *aud-shift* ch) #xF00) v)))
         (4 (setf (aref *aud-bkup* ch) v))
         (5 (setf (aref *aud-ctrl* ch) v))
         (6 (setf (aref *aud-cnt* ch) v))
         (t (setf (aref *aud-other* ch) v
                  (aref *aud-shift* ch) (logior (logand (aref *aud-shift* ch) #x0FF)
                                                (ash (ash v -4) 8)))))))
    ((and (>= off #x40) (<= off #x43)) (setf (aref *aud-atten* (- off #x40)) v))
    ((and (>= off #xA0) (<= off #xAF)) (setf (aref *pal-g* (- off #xA0)) (logand v #x0F)))
    ((and (>= off #xB0) (<= off #xBF)) (setf (aref *pal-br* (- off #xB0)) v))
    (t
     (case off
       (#x44 (setq *mpan* v))
       (#x50 (setq *mstereo* v))
       (#x80 (setq *mikey-irq* (logandc2 *mikey-irq* v)) (mikey-update-irq))
       (#x81 (setq *mikey-irq* (logior *mikey-irq* v)) (mikey-update-irq))
       (#x87
        ;; SYSCTL1: rising edge on bit 0 clocks cartridge block address shift register [MAME]
        (let ((old *sysctl1*))
          (declare (type u8 old))
          (setq *sysctl1* v)
          (when (and (not (logbitp 0 old)) (logbitp 0 v))
            (cart-shift-clock (logand (ash *iodat* -4) 1)))))
       (#x8A (setq *iodir* v))
       (#x8B (setq *iodat* v))
       (#x8C (setq *serctl* (logior (logand v #x7F) #xA0)))
       (#x8D (setq *serdat* v)
             (when (logbitp 7 *serctl*)
               (setq *mikey-irq* (logior *mikey-irq* #x10))
               (mikey-update-irq)))
       (#x90 nil)                       ; SDONEACK
       (#x91 (suzy-run-scb-chain))      ; CPUSLEEP: complete any pending Suzy sprite chain
       (#x92 (setq *dispctl* v))
       (#x93 (setq *pbkup* v))
       (#x94 (setq *dispadr* (dpb v (byte 8 0) *dispadr*)))
       (#x95 (setq *dispadr* (dpb v (byte 8 8) *dispadr*)))
       (otherwise nil))))
  nil)
