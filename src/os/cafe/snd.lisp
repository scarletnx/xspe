;;;; snd.lisp - Cafe OS sndcore2 (AX) audio state, callbacks and DRCVS settings [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative sndcore2 HLE state from [WUT] (include/sndcore2/core.h, device.h, drcvs.h):
;;;;   - AXInit / AXInitWithParams / AXQuit / AXIsInit, renderer sample rate (32 kHz / 48 kHz)
;;;;   - Per-device (TV=0, DRC=1) mode, final-mix callback and per-bus aux callbacks
;;;;   - App frame / exceed callbacks and DRCVS surround configuration

(in-package :os.cafe)

(defconstant +ax-result-success+ 0)

(declaim (type u32 *ax-inited* *ax-renderer* *ax-mixer-sel* *ax-app-frame-cb* *ax-exceed-cb*
               *ax-drcvs-mode*)
         (type (simple-array (unsigned-byte 32) (4)) *ax-dev-mode* *ax-final-cb*)
         (type (simple-array (unsigned-byte 32) (16)) *ax-aux-cb* *ax-aux-ud*))
(defparameter *ax-inited* 0)
(defparameter *ax-renderer* 1) ; 0=32kHz, 1=48kHz [WUT]
(defparameter *ax-mixer-sel* 0)
(defparameter *ax-app-frame-cb* 0)
(defparameter *ax-exceed-cb* 0)
(defparameter *ax-drcvs-mode* 1)
(defparameter *ax-dev-mode* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *ax-final-cb* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-aux-cb* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-aux-ud* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

(defun cafe-ax-reset ()
  "Reset Cafe OS sndcore2 (AX) audio state."
  (setq *ax-inited* 0 *ax-renderer* 1 *ax-mixer-sel* 0
        *ax-app-frame-cb* 0 *ax-exceed-cb* 0 *ax-drcvs-mode* 1)
  (dotimes (i 4)
    (setf (aref *ax-dev-mode* i) 1 (aref *ax-final-cb* i) 0))
  (dotimes (i 16)
    (setf (aref *ax-aux-cb* i) 0 (aref *ax-aux-ud* i) 0))
  nil)

(defun cafe-ax-aux-slot (dev bus)
  "Flat slot index for (DEV 0..3, BUS 0..3)."
  (declare (type u32 dev bus))
  (logior (ash (logand dev 3) 2) (logand bus 3)))

(defun cafe-ax-init (params)
  "AXInit / AXInitWithParams: initialise AX renderer (default 48 kHz) [WUT]."
  (declare (type u32 params))
  (setq *ax-inited* 1
        *ax-renderer* (if (/= params 0) (cafe-hw-read32 params) 1))
  nil)

(defun cafe-ax-get-aux-cb (dev bus out-cb out-ud)
  "AXGetAuxCallback: return registered aux callback and user pointer for (DEV, BUS) [WUT]."
  (declare (type u32 dev bus out-cb out-ud))
  (let ((s (cafe-ax-aux-slot dev bus)))
    (declare (type u32 s))
    (when (/= out-cb 0) (cafe-hw-write32 out-cb (aref *ax-aux-cb* s)))
    (when (/= out-ud 0) (cafe-hw-write32 out-ud (aref *ax-aux-ud* s))))
  +ax-result-success+)

(defun cafe-ax-reg-aux-cb (dev bus cb ud)
  "AXRegisterAuxCallback: store aux callback and user pointer for (DEV, BUS) [WUT]."
  (declare (type u32 dev bus cb ud))
  (let ((s (cafe-ax-aux-slot dev bus)))
    (declare (type u32 s))
    (setf (aref *ax-aux-cb* s) cb
          (aref *ax-aux-ud* s) ud))
  +ax-result-success+)

(defun cafe-ax-get-final-cb (dev out-cb)
  "AXGetDeviceFinalMixCallback: return registered final-mix callback for DEV [WUT]."
  (declare (type u32 dev out-cb))
  (when (/= out-cb 0)
    (cafe-hw-write32 out-cb (aref *ax-final-cb* (logand dev 3))))
  +ax-result-success+)

(defun cafe-ax-reg-final-cb (dev cb)
  "AXRegisterDeviceFinalMixCallback: store final-mix callback for DEV [WUT]."
  (declare (type u32 dev cb))
  (setf (aref *ax-final-cb* (logand dev 3)) cb)
  +ax-result-success+)

(defun cafe-ax-get-dev-mode (dev out-mode)
  "AXGetDeviceMode: write current speaker mode (1 = stereo) for DEV [WUT]."
  (declare (type u32 dev out-mode))
  (when (/= out-mode 0)
    (cafe-hw-write32 out-mode (aref *ax-dev-mode* (logand dev 3))))
  +ax-result-success+)
