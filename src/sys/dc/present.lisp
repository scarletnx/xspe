;;;; present.lisp - Dreamcast picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dc)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun dc-size () (+ *screen-w* (ash *screen-h* 16)))

(defun screen-pixel (x y)
  "the scanned-out pixel at X, Y as #x00RRGGBB"
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* *screen-w* y)))) :le))

(define-picture-hash dc-frame-hash (dc-size) (x y) (screen-pixel x y))

(declaim (notinline dc-show))
(defun dc-show ()
  "show the screen: nothing without a presenter"
  nil)

(defun dc-frame ()
  "a frame ended: shown, hashed when asked"
  (picture-frame-end *frames* 1 dc-show *hash-every* dc-frame-hash (dc-size))
  nil)
