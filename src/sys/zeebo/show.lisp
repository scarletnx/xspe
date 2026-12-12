;;;; show.lisp - Zeebo MDP framebuffer picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.zeebo)

(define-picture-show zeebo-show (zeebo-size) (x y) (logior (ash (zeebo-screen-rgb x y) 8) #xFF))
