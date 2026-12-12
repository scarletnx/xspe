;;;; ym2149.lisp - YM2149 Programmable Sound Generator and MC6850 ACIA stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; YM2149 PSG ($FF8800-$FF88FF, decoded by address bits 1..0):
;;;;   offset 0 write: select register (0..15)
;;;;   offset 0 read:  read selected register
;;;;   offset 2 write: write selected register
;;;;
;;;; MC6850 ACIA ($FFFC00-$FFFC07):
;;;;   $FFFC00 keyboard ACIA control/status (bit 1 = TDRE ready)
;;;;   $FFFC02 keyboard ACIA data
;;;;   $FFFC04 MIDI ACIA control/status (bit 1 = TDRE ready)
;;;;   $FFFC06 MIDI ACIA data

(in-package :sys.st)

(declaim (type u8 *ym-sel* *acia-kbd-ctrl* *acia-midi-ctrl*)
         (type (simple-array u8 (16)) *ym-regs*))

(defparameter *ym-sel* 0)
(defparameter *ym-regs* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *acia-kbd-ctrl* 0)
(defparameter *acia-midi-ctrl* 0)

(defun ym-power-on ()
  (setq *ym-sel* 0 *acia-kbd-ctrl* 0 *acia-midi-ctrl* 0)
  (dotimes (i 16) (setf (aref *ym-regs* i) 0))
  ;; Port A defaults: floppy drive select lines deselected (bits 2..0 = 111)
  (setf (aref *ym-regs* 14) #x07)
  nil)

(defun ym-read8 (off)
  (declare (type u8 off))
  (if (= (logand off 2) 0)
      (aref *ym-regs* *ym-sel*)
      #xFF))

(defun ym-write8 (off v)
  (declare (type u8 off v))
  (if (= (logand off 2) 0)
      (setq *ym-sel* (logand v #x0F))
      (setf (aref *ym-regs* *ym-sel*) v))
  nil)

(defun acia-read8 (off)
  (declare (type u8 off))
  (case off
    (0 #x02)                            ; keyboard ACIA status: TX data register empty
    (4 #x02)                            ; MIDI ACIA status: TX data register empty
    (t 0)))

(defun acia-write8 (off v)
  (declare (type u8 off v))
  (case off
    (0 (setq *acia-kbd-ctrl* v))
    (4 (setq *acia-midi-ctrl* v)))
  nil)
