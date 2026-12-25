;;;; show.lisp - ARM Versatile Express PL111 scanout through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.vexpress)

(define-picture-show vexpress-show (vexpress-fb-size) (x y) (vexpress-fb-pixel x y))
