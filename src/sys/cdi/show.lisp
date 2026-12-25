;;;; show.lisp - Philips CD-i MCD212 picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cdi)

(define-picture-show cdi-show (cdi-size) (x y) (logior (ash (cdi-pixel x y) 8) #xFF))
