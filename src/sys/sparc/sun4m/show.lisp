;;;; show.lisp - SPARC sun4m TCX / CG3 framebuffer picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sun4m)

(define-picture-show sun4m-show (sun4m-size) (x y) (sun4m-pixel x y))
