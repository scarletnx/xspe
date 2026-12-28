;;;; show.lisp - Wii U dual-screen (TV + GamePad DRC) picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(define-picture-show wiiu-show (wiiu-dual-size) (x y) (logior (ash (wiiu-dual-pixel x y) 8) #xFF))
