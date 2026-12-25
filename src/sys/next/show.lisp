;;;; show.lisp - NeXT 1120x832 display picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.next)

(define-picture-show next-show (next-size) (x y) (logior (ash (next-pixel x y) 8) #xFF))
