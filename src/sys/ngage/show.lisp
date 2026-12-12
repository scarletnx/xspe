;;;; show.lisp - N-Gage 176x208 LCD picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ngage)

(define-picture-show ngage-show (ngage-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
