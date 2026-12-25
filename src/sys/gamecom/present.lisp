;;;; present.lisp - Tiger Game.com 200x160 picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gamecom)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun gamecom-size () (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* y +screen-w+)))) :le))

(define-picture-hash gamecom-frame-hash (gamecom-size) (x y) (screen-pixel x y))

(declaim (notinline gamecom-show))
(defun gamecom-show () nil)

(defun gamecom-frame ()
  (picture-frame-end *frames* 1 gamecom-show *hash-every* gamecom-frame-hash (gamecom-size))
  nil)
