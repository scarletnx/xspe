;;;; present.lisp - NeXT 1120x832 display scan-out, hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.next)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun next-size ()
  (+ +screen-w+ (ash +screen-h+ 16)))

(defun next-pixel (x y)
  "Rendered 1120x832 NeXT display pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (mem-read 32 (+ +screen-base+ (* (+ x (* y +screen-w+)) 4)) :be))

(define-picture-hash next-frame-hash (next-size) (x y) (next-pixel x y))

(declaim (notinline next-show))
(defun next-show () nil)

(defun next-frame ()
  (video-render-frame)
  (picture-frame-end *frames* 1 next-show *hash-every* next-frame-hash (next-size))
  nil)
