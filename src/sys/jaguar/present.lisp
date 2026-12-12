;;;; present.lisp - Jaguar 320x240 display scan-out, hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun jaguar-size ()
  (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  "Rendered 320x240 pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* (+ x (* y +screen-w+)) 4))))

(define-picture-hash jaguar-frame-hash (jaguar-size) (x y) (screen-pixel x y))

(declaim (notinline jaguar-show))
(defun jaguar-show () nil)

(defun jaguar-frame ()
  (picture-frame-end *frames* 1 jaguar-show *hash-every* jaguar-frame-hash (jaguar-size))
  nil)
