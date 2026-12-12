;;;; present.lisp - Saturn framebuffer hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun saturn-size ()
  (+ *screen-w* (ash *screen-h* 16)))

(defun screen-pixel (x y)
  "Rendered Saturn pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* y *screen-w*)))) :le))

(define-picture-hash saturn-frame-hash (saturn-size) (x y) (screen-pixel x y))

(declaim (notinline saturn-show))
(defun saturn-show ()
  "Show the Saturn screen: no-op without a presenter."
  nil)

(defun saturn-frame ()
  (picture-frame-end *frames* 1 saturn-show *hash-every* saturn-frame-hash (saturn-size))
  nil)
