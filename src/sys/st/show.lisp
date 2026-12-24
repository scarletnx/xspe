;;;; show.lisp - the Atari ST's 640x400 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.st)

(define-picture-show st-show (st-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::stshift-screen-nodes :rows st-rows)
