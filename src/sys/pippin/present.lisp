;;;; present.lisp - Apple Bandai Pippin TAOS display scan-out, hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pippin)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun pippin-size ()
  (+ *taos-vid-w* (ash *taos-vid-h* 16)))

(defun pippin-pixel (x y)
  "Rendered TAOS pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (mem-read 32 (+ +screen-base+ (* (+ x (* y +screen-maxw+)) 4)) :be))

(define-picture-hash pippin-frame-hash (pippin-size) (x y) (pippin-pixel x y))

(declaim (notinline pippin-show))
(defun pippin-show () nil)

(defun pippin-frame ()
  (taos-render-frame)
  (picture-frame-end *frames* 1 pippin-show *hash-every* pippin-frame-hash (pippin-size))
  nil)
