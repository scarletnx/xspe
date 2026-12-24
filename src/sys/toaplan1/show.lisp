;;;; show.lisp - Toaplan 1 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.toaplan1)

;; the picture of src/isa/tilevid, run by the graphics chip on what each line saw (video.lisp)
(define-picture-show tp1-show (tp1-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::tilevid-tp1-nodes :rows tp1-rows)
