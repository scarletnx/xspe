;;;; show.lisp - Atari XEGS screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.xegs)

(define-picture-show xegs-show (xegs-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
