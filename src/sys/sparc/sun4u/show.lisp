;;;; show.lisp - SPARC64 sun4u / sun4v PCI VGA picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sun4u)

(define-picture-show sun4u-show (vga-size *vga*) (x y) (vga-pixel *vga* x y))
