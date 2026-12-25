;;;; show.lisp - SuperH R2D-PLUS SM501 display presentation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.r2d)

(define-picture-show r2d-show (r2d-picture-size) (x y) (r2d-pixel x y))
