;;;; show.lisp - Atari 5200 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a5200)

(define-picture-show a52-show (a52-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
