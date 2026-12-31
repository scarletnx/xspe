;;;; legacy.lisp - PC ISA legacy devices: dual 8259A, 8254 PIT, MC146818 RTC, 8237 DMA, 16550A COM1, i8042 PS/2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Standard IBM PC/AT and PIIX3 legacy I/O port map ([IBMAT], [PIIX3] Table 5,
;;;; [QEMU-PC] *(unverified)*).

(in-package :sys.pc)

(declaim (type i8259 *pic-m* *pic-s*)
         (type i8254 *pit*)
         (type rtc *rtc*)
         (type isadma *isadma*)
         (type uart *uart*)
         (type dev.input.ps2:kbc *kbc*)
         (type u32 *smi-pending* *rtc-index* *rtc-index2* *portb* *post* *apm-c* *apm-s*
               *debugcon* *reset-req* *isa-lines* *pci-lines* *kbc-lines*))
(defparameter *pic-m* (make-i8259))
(defparameter *pic-s* (make-i8259 :slave-p 1))
(defparameter *pit* (make-i8254))
(defparameter *rtc* (make-rtc))
(defparameter *isadma* (make-isadma))
(defparameter *uart* (make-uart :console 1))
(defparameter *kbc* (dev.input.ps2:make-kbc))
(defparameter *smi-pending* 0)
(defparameter *rtc-index* 0)
(defparameter *rtc-index2* 0)
(defparameter *portb* 0)
(defparameter *post* 0)
(defparameter *apm-c* 0)
(defparameter *apm-s* 0)
(defparameter *debugcon* 0)
(defparameter *reset-req* 0)
(defparameter *isa-lines* 0)
(defparameter *pci-lines* 0)
(defparameter *kbc-lines* 0)

;; a real board's controller answers after a while: until *KBC-DUE* its output buffer is seen empty and its lines low
;; (firmware reads port 60h once to clear it between a command and the wait for the reply)
;; its input buffer is full a little while, which some firmware asks to see. A byte already seen stays there
(declaim (type u64 *kbc-due* *kbc-taken*))
(defparameter *kbc-due* 0)
(defparameter *kbc-taken* 0)            ; until when the input buffer is full
(defconstant +kbc-latency+ 10000)       ; 100 us in +CPU-HZ+ ticks *(unverified: a scale, not a measurement)*

(defun kbc-waits-p () (and (pc-has :board) (< *ticks* *kbc-due*)))
(defun kbc-seen-p ()
  "is a byte in the output buffer that the program can see?"
  (and (not (kbc-waits-p)) (logbitp 0 (dev.input.ps2::kc-status *kbc*))))
(defun kbc-board-lines ()
  "IRQ 1 and IRQ 12 of a real board: an 8042 raises IRQ 1 with the output buffer while the command byte's bit 0 is set,
   and its own replies come while the keyboard is off too ([IBMAT], \"Keyboard Controller\")"
  (cond ((kbc-waits-p) 0)
        ((and (kbc-seen-p) (logbitp 0 (dev.input.ps2::kc-mode *kbc*))
              (not (logbitp 5 (dev.input.ps2::kc-status *kbc*))))
         1)
        (t (dev.input.ps2:kbc-lines *kbc*))))
(defun kbc-later () (when (pc-has :board) (setq *kbc-due* (+ *ticks* +kbc-latency+) *recheck* 1)) nil)

(defun cmos-fill ()
  "Populate standard CMOS bytes for SeaBIOS / PC firmware ([QEMU-PC] *(unverified)*)."
  (let* ((kb (if (> *ram-top* #x100000) (- (floor *ram-top* 1024) 1024) 0))
         (k1 (min kb #xFBC0))
         (m16 (if (> *ram-top* #x1000000) (floor (- *ram-top* #x1000000) #x10000) 0)))
    (declare (type u32 kb k1 m16))
    (rtc-set-cmos *rtc* #x10 0)
    (rtc-set-cmos *rtc* #x14 #x06)
    (rtc-set-cmos *rtc* #x15 #x80)
    (rtc-set-cmos *rtc* #x16 #x02)
    (rtc-set-cmos *rtc* #x17 (logand k1 #xFF))
    (rtc-set-cmos *rtc* #x18 (ash k1 -8))
    (rtc-set-cmos *rtc* #x30 (logand k1 #xFF))
    (rtc-set-cmos *rtc* #x31 (ash k1 -8))
    (rtc-set-cmos *rtc* #x34 (logand m16 #xFF))
    (rtc-set-cmos *rtc* #x35 (ash m16 -8))
    (let ((h (ash (- *ram-high* #x100000000) -16)))
      (declare (type u64 h))
      (rtc-set-cmos *rtc* #x5B (ldb (byte 8 0) h))
      (rtc-set-cmos *rtc* #x5C (ldb (byte 8 8) h))
      (rtc-set-cmos *rtc* #x5D (ldb (byte 8 16) h)))
    (rtc-set-cmos *rtc* #x5F 0)
    (rtc-set-cmos *rtc* #x32 #x20)
    (rtc-set-cmos *rtc* #x3D #x32)
    (rtc-set-cmos *rtc* #x38 #x00))
  nil)

(defun portb-status ()
  (let ((refresh (logand (floor *ticks* (floor +cpu-hz+ 66666)) 1)))
    (declare (type u32 refresh))
    (logior (logand *portb* 3) (ash refresh 4) (ash (i8254-out *pit* 2 (pit-now)) 5))))

(defun legacy-reset ()
  (i8259-reset *pic-m*)
  (i8259-reset *pic-s*)
  (i8254-reset *pit*)
  (rtc-reset *rtc*)
  (rtc-set-epoch *rtc* 1767225600)
  (if (pc-has :board) (board-cmos-fill) (cmos-fill))
  (isadma-reset *isadma*)
  (uart-reset *uart*)
  (dev.input.ps2:kbc-reset *kbc*)
  (setq *smi-pending* 0 *rtc-index* 0 *rtc-index2* 0 *portb* 0 *post* 0
        *apm-c* 0 *apm-s* 0 *reset-req* 0 *isa-lines* 0 *pci-lines* 0 *kbc-lines* 0 *kbc-due* 0 *kbc-taken* 0)
  nil)
