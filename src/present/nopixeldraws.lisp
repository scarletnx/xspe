;;;; nopixeldraws.lisp - DEFINE-PIXEL-DRAWS (pixeldraws.lisp) for a GPU host without the compute rasterizer's calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-pixel-draws)))

(defmacro define-pixel-draws ((name (state type) command) &rest description)
  (declare (ignore description))
  `(defun ,name (,state ,command from to)
     "2: this host draws no primitive from a machine's rules; the caller sends what the processor drew"
     (declare (type ,type ,state) (type u32 ,command) (type s32 from to) (ignore ,state ,command from to))
     2))
