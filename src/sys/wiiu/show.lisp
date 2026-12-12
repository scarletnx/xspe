;;;; show.lisp - Wii U TV framebuffer through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(define-picture-show wiiu-show (wiiu-size) (x y) (logior (ash (tv-pixel x y) 8) #xFF))
