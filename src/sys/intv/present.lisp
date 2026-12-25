;;;; present.lisp - Mattel Intellivision 160x192 picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.intv)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun intv-size () (+ +screen-w+ (ash +screen-h+ 16)))

(defun screen-pixel (x y)
  "screen pixel at (X, Y) as #x00RRGGBB"
  (declare (type u32 x y))
  (stic-pixel x y))

(define-picture-hash intv-frame-hash (intv-size) (x y) (screen-pixel x y))

(declaim (notinline intv-show))
(defun intv-show ()
  "show the screen: nothing without a presenter"
  nil)

(defun intv-frame ()
  "a frame ended: shown, hashed when asked"
  (picture-frame-end *frames* 1 intv-show *hash-every* intv-frame-hash (intv-size))
  nil)
