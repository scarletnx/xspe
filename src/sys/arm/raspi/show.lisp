;;;; show.lisp - Raspberry Pi VideoCore framebuffer scanout through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.raspi)

(define-picture-show raspi-show (raspi-fb-size) (x y) (raspi-fb-pixel x y))
