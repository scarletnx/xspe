;;;; show.lisp - Tiger Game.com 200x160 4-shade LCD display through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gamecom)

(define-picture-show gamecom-show (gamecom-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
