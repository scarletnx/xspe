;;;; show.lisp - PowerPC Mac VGA picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ppcmac)

(define-picture-show ppcmac-show (vga-size *vga*) (x y) (vga-pixel *vga* x y))
