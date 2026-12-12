;;;; present.lisp - PC Engine 256x240 picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pce)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun pce-size ()
  (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* y +screen-w+)))) :le))

(define-picture-hash pce-frame-hash (pce-size) (x y) (screen-pixel x y))

(declaim (notinline pce-show))
(defun pce-show () nil)

(defun pce-frame ()
  (picture-frame-end *frames* 1 pce-show *hash-every* pce-frame-hash (pce-size))
  nil)
