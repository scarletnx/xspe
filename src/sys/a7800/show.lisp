;;;; show.lisp - Atari 7800 MARIA 320x240 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a7800)

(define-picture-show a78-show (a78-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
