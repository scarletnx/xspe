;;;; show.lisp - HP PA-RISC display presentation (Artist / PCI std VGA).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.parisc)

(define-picture-show parisc-show (parisc-picture-size) (x y) (parisc-pixel x y))
