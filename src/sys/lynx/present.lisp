;;;; present.lisp - Atari Lynx 160x102 picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.lynx)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun lynx-size () (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* y +screen-w+)))) :le))

(define-picture-hash lynx-frame-hash (lynx-size) (x y) (screen-pixel x y))

(declaim (notinline lynx-show))
(defun lynx-show () nil)

(defun lynx-frame ()
  (picture-frame-end *frames* 1 lynx-show *hash-every* lynx-frame-hash (lynx-size))
  nil)
