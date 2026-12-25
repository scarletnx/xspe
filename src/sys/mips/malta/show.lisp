;;;; show.lisp - MIPS Boards PCI VGA picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.malta)

(define-picture-show malta-show (vga-size *vga*) (x y) (vga-pixel *vga* x y))
