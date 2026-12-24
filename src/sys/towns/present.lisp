;;;; present.lisp - FM Towns 320x240 display scan-out, hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.towns)

(defun towns-size ()
  "Packed (width | (height << 16)) for lib picture helpers."
  (+ *fb-w* (ash *fb-h* 16)))

(defun towns-screen-rgb (x y)
  (declare (type u32 x y))
  (towns-pixel x y))

(define-picture-hash towns-frame-hash (towns-size) (x y) (towns-screen-rgb x y))

(declaim (notinline towns-show))
(defun towns-show () nil)

(defun towns-present-frame ()
  "Draw the picture, push through TOWNS-SHOW, and optionally log hash."
  (towns-draw)
  (picture-frame-end *frames* 1 towns-show *hash-every* towns-frame-hash (towns-size))
  nil)
