;;;; show.lisp - NEC PC-FX 256x240 picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

(define-picture-show pcfx-show (pcfx-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
