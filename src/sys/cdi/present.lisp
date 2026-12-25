;;;; present.lisp - Philips CD-i MCD212 display scan-out, hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cdi)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun cdi-size ()
  (+ (mcd212-width) (ash (mcd212-height) 16)))

(defun cdi-pixel (x y)
  "Rendered MCD212 pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (mem-read 32 (+ +screen-base+ (* (+ x (* y +screen-maxw+)) 4)) :be))

(define-picture-hash cdi-frame-hash (cdi-size) (x y) (cdi-pixel x y))

(declaim (notinline cdi-show))
(defun cdi-show () nil)

(defun cdi-frame ()
  (picture-frame-end *frames* 1 cdi-show *hash-every* cdi-frame-hash (cdi-size))
  nil)
