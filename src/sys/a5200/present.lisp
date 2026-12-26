;;;; present.lisp - Atari 5200 320x192 picture: hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a5200)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun a52-size () (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (a52-pixel x y))

(define-picture-hash a52-frame-hash (a52-size) (x y) (screen-pixel x y))

(declaim (notinline a52-show))
(defun a52-show () nil)

(defun a52-frame ()
  (picture-frame-end *frames* 1 a52-show *hash-every* a52-frame-hash (a52-size))
  nil)
