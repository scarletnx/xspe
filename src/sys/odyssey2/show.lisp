;;;; show.lisp - Odyssey 2 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.odyssey2)

(define-picture-show o2-show (o2-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::i8244-nodes :rows o2-rows)
