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

;; the PSG's two places by address bit 1: the selected register's number (which reads that register back), then its data
(defdevice st-ym :size 4 :width 8 :rest #xFF)
(defdevreg st-ym select        (0 :count 2) :access :wo :place *ym-sel* :keep #x0F)
(defdevreg st-ym selected-read (0 :count 2) :access :ro :place (aref *ym-regs* *ym-sel*))
(defdevreg st-ym data          (2 :count 2) :access :wo :place (aref *ym-regs* *ym-sel*))
(define-device-access st-ym :read ym-read8 :write ym-write8)

;; the two ACIAs: a status that says that the transmit register is empty (bit 1), and the control written over it
(defdevice st-acia :size #x100 :width 8)
(defdevreg st-acia keyboard-status  0 :access :ro :read #x02)
(defdevreg st-acia keyboard-control 0 :access :wo :place *acia-kbd-ctrl*)
(defdevreg st-acia midi-status      4 :access :ro :read #x02)
(defdevreg st-acia midi-control     4 :access :wo :place *acia-midi-ctrl*)
(define-device-access st-acia :read acia-read8 :write acia-write8)
