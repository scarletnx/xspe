;;;; clio.lisp - 3DO CLIO ASIC: timers, interrupt controller (INT0/INT1 -> IRQ/FIQ) and VDL pointer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at $03400000-$034FFFFF (word-aligned 32-bit registers):
;;;;   +$0000  CLIO_REV     ($02020000)
;;;;   +$0028  VCNT         (current video scanline)
;;;;   +$0030  VDLPTR       (VDL list / framebuffer pointer)
;;;;   +$0034  DISPCTL      (bit 0 = display enable, bit 1 = VDL chain mode)
;;;;   +$0040  INT0_STAT    (read: status; write: set bits)
;;;;   +$0044  INT0_CLR     (write-1-to-clear INT0_STAT)
;;;;   +$0048  INT0_EN_SET  (read: INT0_EN; write: set enable bits)
;;;;   +$004C  INT0_EN_CLR  (write-1-to-clear INT0_EN)
;;;;   +$0060  INT1_STAT / +$0064 INT1_CLR / +$0068 INT1_EN_SET / +$006C INT1_EN_CLR
;;;;   +$0080  FIQ_EN       (INT0 bits routed to ARM FIQ line)
;;;;   +$0100-$017F  16 x 16-bit timers (T0..T15: counter at +$100+8i, reload at +$104+8i)
;;;;   +$0200  TMR_EN_SET / +$0204 TMR_EN_CLR / +$0208 TMR_REL_SET / +$020C TMR_REL_CLR
;;;;
;;;; INT0 bits:
;;;;   bit 0: V0 (VBlank start, line 240)
;;;;   bit 1: V1 (frame end, line 262 -> 0)
;;;;   bits 3,5,7,9,11,13,15,17: odd timers T1,T3,T5,T7,T9,T11,T13,T15 underflow

(in-package :sys.threedo)

(defconstant +clio-rev+ #x02020000)
(defconstant +int0-v0+ #x00000001)
(defconstant +int0-v1+ #x00000002)

(declaim (type u32 *clio-vdlptr* *clio-dispctl* *clio-int0* *clio-int0-en*
               *clio-int1* *clio-int1-en* *clio-fiq-en* *clio-tmr-en* *clio-tmr-rel*
               *clio-tmr-accum*)
         (type (simple-array u16 (16)) *clio-tcnt* *clio-trel*))

(defparameter *clio-vdlptr* 0)
(defparameter *clio-dispctl* 1)
(defparameter *clio-int0* 0)
(defparameter *clio-int0-en* 0)
(defparameter *clio-int1* 0)
(defparameter *clio-int1-en* 0)
(defparameter *clio-fiq-en* 0)
(defparameter *clio-tmr-en* 0)
(defparameter *clio-tmr-rel* 0)
(defparameter *clio-tmr-accum* 0)
(defparameter *clio-tcnt* (make-array 16 :element-type 'u16 :initial-element 0))
(defparameter *clio-trel* (make-array 16 :element-type 'u16 :initial-element 0))

(defun clio-update-irq ()
  "drive the ARM60 IRQ and FIQ lines from CLIO INT0/INT1"
  (let* ((active0 (logand *clio-int0* *clio-int0-en*))
         (active1 (logand *clio-int1* *clio-int1-en*))
         (fiq (logand active0 *clio-fiq-en*))
         (irq0 (logand active0 (logxor *clio-fiq-en* #xFFFFFFFF))))
    (declare (type u32 active0 active1 fiq irq0))
    (setf (arm-fiq-line *cpu*) (if (/= fiq 0) 1 0)
          (arm-irq-line *cpu*) (if (or (/= irq0 0) (/= active1 0)) 1 0)))
  nil)

(defun clio-power-on ()
  (setq *clio-vdlptr* 0
        *clio-dispctl* 1
        *clio-int0* 0
        *clio-int0-en* 0
        *clio-int1* 0
        *clio-int1-en* 0
        *clio-fiq-en* 0
        *clio-tmr-en* 0
        *clio-tmr-rel* 0
        *clio-tmr-accum* 0)
  (dotimes (i 16)
    (setf (aref *clio-tcnt* i) 0
          (aref *clio-trel* i) 0))
  (clio-update-irq)
  nil)

(defun clio-raise-int0 (mask)
  (declare (type u32 mask))
  (setq *clio-int0* (logior *clio-int0* mask))
  (clio-update-irq)
  nil)

(defun clio-tick (cpu-cycles)
  "advance CLIO hardware timers (1 tick per 16 CPU cycles ~= 781 kHz)"
  (declare (type u32 cpu-cycles))
  (when (/= *clio-tmr-en* 0)
    (let ((acc (+ *clio-tmr-accum* cpu-cycles)))
      (declare (type u32 acc))
      (let ((ticks (ash acc -4)))
        (declare (type u32 ticks))
        (setq *clio-tmr-accum* (logand acc 15))
        (when (> ticks 0)
          (dotimes (i 16)
            (when (/= (logand (ash *clio-tmr-en* (- i)) 1) 0)
              (let ((c (aref *clio-tcnt* i)))
                (declare (type u16 c))
                (if (<= c ticks)
                    (progn
                      (if (/= (logand (ash *clio-tmr-rel* (- i)) 1) 0)
                          (setf (aref *clio-tcnt* i) (aref *clio-trel* i))
                          (progn
                            (setf (aref *clio-tcnt* i) 0)
                            (setq *clio-tmr-en* (logand *clio-tmr-en* (logxor (ash 1 i) #xFFFFFFFF)))))
                      ;; Odd timers 1..15 raise INT0 bits 3,5,...,17
                      (when (= (logand i 1) 1)
                        (clio-raise-int0 (ash 1 (+ i 2)))))
                    (setf (aref *clio-tcnt* i) (wrap 16 (- c ticks)))))))))))
  nil)

(defun clio-read32 (off)
  (declare (type u32 off))
  (let ((r (logand off #xFFFC)))
    (declare (type u32 r))
    (cond
      ((= r #x0000) +clio-rev+)
      ((= r #x0028) *scanline*)
      ((= r #x0030) *clio-vdlptr*)
      ((= r #x0034) *clio-dispctl*)
      ((= r #x0040) *clio-int0*)
      ((= r #x0048) *clio-int0-en*)
      ((= r #x0060) *clio-int1*)
      ((= r #x0068) *clio-int1-en*)
      ((= r #x0080) *clio-fiq-en*)
      ((and (>= r #x0100) (< r #x0180))
       (let ((idx (ash (- r #x0100) -3)))
         (declare (type u8 idx))
         (if (= (logand r 4) 0)
             (aref *clio-tcnt* idx)
             (aref *clio-trel* idx))))
      ((= r #x0200) *clio-tmr-en*)
      ((= r #x0208) *clio-tmr-rel*)
      (t 0))))

(defun clio-write32 (off v)
  (declare (type u32 off v))
  (let ((r (logand off #xFFFC)))
    (declare (type u32 r))
    (cond
      ((= r #x0030)
       (setq *clio-vdlptr* v
             *vdl-head* v))
      ((= r #x0034) (setq *clio-dispctl* v))
      ((= r #x0040)
       (setq *clio-int0* (logior *clio-int0* v))
       (clio-update-irq))
      ((= r #x0044)
       (setq *clio-int0* (logand *clio-int0* (logxor v #xFFFFFFFF)))
       (clio-update-irq))
      ((= r #x0048)
       (setq *clio-int0-en* (logior *clio-int0-en* v))
       (clio-update-irq))
      ((= r #x004C)
       (setq *clio-int0-en* (logand *clio-int0-en* (logxor v #xFFFFFFFF)))
       (clio-update-irq))
      ((= r #x0060)
       (setq *clio-int1* (logior *clio-int1* v))
       (clio-update-irq))
      ((= r #x0064)
       (setq *clio-int1* (logand *clio-int1* (logxor v #xFFFFFFFF)))
       (clio-update-irq))
      ((= r #x0068)
       (setq *clio-int1-en* (logior *clio-int1-en* v))
       (clio-update-irq))
      ((= r #x006C)
       (setq *clio-int1-en* (logand *clio-int1-en* (logxor v #xFFFFFFFF)))
       (clio-update-irq))
      ((= r #x0080)
       (setq *clio-fiq-en* v)
       (clio-update-irq))
      ((and (>= r #x0100) (< r #x0180))
       (let ((idx (ash (- r #x0100) -3)))
         (declare (type u8 idx))
         (if (= (logand r 4) 0)
             (setf (aref *clio-tcnt* idx) (logand v #xFFFF))
             (setf (aref *clio-trel* idx) (logand v #xFFFF)))))
      ((= r #x0200) (setq *clio-tmr-en* (logior *clio-tmr-en* (logand v #xFFFF))))
      ((= r #x0204) (setq *clio-tmr-en* (logand *clio-tmr-en* (logxor (logand v #xFFFF) #xFFFF))))
      ((= r #x0208) (setq *clio-tmr-rel* (logior *clio-tmr-rel* (logand v #xFFFF))))
      ((= r #x020C) (setq *clio-tmr-rel* (logand *clio-tmr-rel* (logxor (logand v #xFFFF) #xFFFF))))))
  nil)
