;;;; jerry.lisp - Jaguar Jerry custom chip ($F10000-$F1FFFF): JPIT1/2, J_INT, JOYSTICK/JOYBUTS,
;;;;              8 KiB DSP local SRAM ($F1B000-$F1CFFF), and clean JRISC DSP execution refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(declaim (type u16 *jpit1* *jpit2* *j-int-enable* *j-int-pend* *joystick* *joybuts*)
         (type u32 *jpit-cnt* *dsp-flags* *dsp-ctrl* *dsp-pc* *jrisc-refusals*)
         (type (simple-array (unsigned-byte 8) (8192)) *dsp-sram*))

(defparameter *jpit1* 0)
(defparameter *jpit2* 0)
(defparameter *jpit-cnt* 0)
(defparameter *j-int-enable* 0)
(defparameter *j-int-pend* 0)
(defparameter *joystick* #xFFFF)        ; active-low joypad matrix (all released)
(defparameter *joybuts* #x001F)         ; active-low fire buttons (released) + bit 4 NTSC=1
(defparameter *dsp-flags* 0)
(defparameter *dsp-ctrl* 0)
(defparameter *dsp-pc* 0)
(defparameter *jrisc-refusals* 0)
(defparameter *dsp-sram* (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 0))

(defun jerry-reset ()
  (setq *jpit1* 0 *jpit2* 0 *jpit-cnt* 0
        *j-int-enable* 0 *j-int-pend* 0
        *joystick* #xFFFF *joybuts* #x001F
        *dsp-flags* 0 *dsp-ctrl* 0 *dsp-pc* 0)
  (dotimes (i 8192) (setf (aref *dsp-sram* i) 0))
  nil)

(defun jerry-step-line ()
  "Tick Jerry programmable timer (JPIT1/JPIT2) once per scanline."
  (when (and (> *jpit1* 0) (> *jpit2* 0))
    (if (> *jpit-cnt* 0)
        (setq *jpit-cnt* (- *jpit-cnt* 1))
        (progn
          (setq *jpit-cnt* *jpit2*
                *j-int-pend* (logior *j-int-pend* #x0008)) ; bit 3: Timer 1
          (when (/= (logand *j-int-pend* *j-int-enable*) 0)
            (tom-raise-irq #x0010)))))  ; bit 4 in Tom INT1: Jerry IRQ
  nil)

(defun jerry-sram-r8 (off)
  (declare (type u32 off))
  (aref *dsp-sram* (logand off #x1FFF)))

(defun jerry-sram-w8 (off v)
  (declare (type u32 off) (type u8 v))
  (setf (aref *dsp-sram* (logand off #x1FFF)) v)
  nil)

(defun jerry-read16 (off)
  "Read 16-bit register/SRAM from Jerry ($F10000 + OFF)."
  (declare (type u32 off))
  (let ((o (logand off #xFFFE)))
    (declare (type u32 o))
    (cond
      ((and (>= o #xB000) (< o #xD000))
       (let ((s (- o #xB000)))
         (declare (type u32 s))
         (logior (ash (jerry-sram-r8 s) 8) (jerry-sram-r8 (+ s 1)))))
      ((= o #x0020) *j-int-pend*)
      ((= o #x4000) *joystick*)
      ((= o #x4002) *joybuts*)
      ((= o #xA100) (ldb (byte 16 16) *dsp-flags*))
      ((= o #xA102) (ldb (byte 16 0) *dsp-flags*))
      ((= o #xA110) (ldb (byte 16 16) *dsp-pc*))
      ((= o #xA112) (ldb (byte 16 0) *dsp-pc*))
      ((= o #xA114) (ldb (byte 16 16) *dsp-ctrl*))
      ((= o #xA116) (ldb (byte 16 0) *dsp-ctrl*))
      (t 0))))

(defun jerry-write16 (off v)
  "Write 16-bit register/SRAM to Jerry ($F10000 + OFF)."
  (declare (type u32 off) (type u16 v))
  (let ((o (logand off #xFFFE)))
    (declare (type u32 o))
    (cond
      ((and (>= o #xB000) (< o #xD000))
       (let ((s (- o #xB000)))
         (declare (type u32 s))
         (jerry-sram-w8 s (ldb (byte 8 8) v))
         (jerry-sram-w8 (+ s 1) (ldb (byte 8 0) v))))
      ((= o #x0000) (setq *jpit1* v))
      ((= o #x0002) (setq *jpit2* v *jpit-cnt* v))
      ((= o #x0020)
       (setq *j-int-enable* (logand v #x003F)
             *j-int-pend* (logand *j-int-pend* (logxor #xFFFF (ldb (byte 6 8) v)))))
      ((= o #x4000)
       ;; Joypad matrix select (bit 15 = audio mute; low bits select row; default all released)
       (setq *joystick* (logior #xFF00 (logand v #x00FF))))
      ((= o #xA100) (setq *dsp-flags* (logior (ash v 16) (logand *dsp-flags* #xFFFF))))
      ((= o #xA102) (setq *dsp-flags* (logior (logand *dsp-flags* #xFFFF0000) v)))
      ((= o #xA110) (setq *dsp-pc* (logior (ash v 16) (logand *dsp-pc* #xFFFF))))
      ((= o #xA112) (setq *dsp-pc* (logior (logand *dsp-pc* #xFFFF0000) v)))
      ((= o #xA114) (setq *dsp-ctrl* (logior (ash v 16) (logand *dsp-ctrl* #xFFFF))))
      ((= o #xA116)
       (setq *dsp-ctrl* (logior (logand *dsp-ctrl* #xFFFF0000) (logand v #xFFFE)))
       (when (/= (logand v 1) 0)
         (setq *jrisc-refusals* (+ *jrisc-refusals* 1)
               *jag-stop* 2)
         (say 0 "jaguar: Jerry JRISC DSP execution (D_CTRL GO=1, D_PC 0x"
              (hex *dsp-pc* 6) ") is not described yet")))))
  nil)

(defun jerry-read32 (off)
  (declare (type u32 off))
  (logior (ash (jerry-read16 off) 16) (jerry-read16 (+ off 2))))

(defun jerry-write32 (off v)
  (declare (type u32 off v))
  (jerry-write16 off (ldb (byte 16 16) v))
  (jerry-write16 (+ off 2) (ldb (byte 16 0) v))
  nil)
