;;;; present.lisp - Atari XEGS 320x192 picture: hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.xegs)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun xegs-size () (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (xegs-pixel x y))

(define-picture-hash xegs-frame-hash (xegs-size) (x y) (screen-pixel x y))

(declaim (notinline xegs-show))
(defun xegs-show () nil)

(defun xegs-frame ()
  (picture-frame-end *frames* 1 xegs-show *hash-every* xegs-frame-hash (xegs-size))
  nil)
