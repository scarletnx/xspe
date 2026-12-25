;;;; present.lisp - Atari 7800 320x240 picture: hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a7800)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun a78-size () (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (maria-pixel x y))

(define-picture-hash a78-frame-hash (a78-size) (x y) (screen-pixel x y))

(declaim (notinline a78-show))
(defun a78-show () nil)

(defun a78-frame ()
  (picture-frame-end *frames* 1 a78-show *hash-every* a78-frame-hash (a78-size))
  nil)
