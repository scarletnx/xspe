;;;; show.lisp - PC Engine 256x240 picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pce)

(define-picture-show pce-show (pce-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
