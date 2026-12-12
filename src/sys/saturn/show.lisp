;;;; show.lisp - Saturn VDP1/VDP2 picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(define-picture-show saturn-show (saturn-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
