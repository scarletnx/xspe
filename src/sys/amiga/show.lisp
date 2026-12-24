;;;; show.lisp - Amiga 500 320x256 picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.amiga)

(define-picture-show amiga-show (amiga-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::denise-screen-nodes :rows amiga-rows)
