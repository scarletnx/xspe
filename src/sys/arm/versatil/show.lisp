;;;; show.lisp - ARM Versatile / RealView / Integrator/CP PL110/PL111 scanout through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.versatil)

(define-picture-show versatil-show (versatil-fb-size) (x y) (versatil-fb-pixel x y))
