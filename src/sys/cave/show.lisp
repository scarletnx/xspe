;;;; show.lisp - CAVE screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cave)

;; the picture of src/isa/tilevid, run by the graphics chip on what each line saw (video.lisp)
(define-picture-show cave-show (cave-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::tilevid-cave-nodes :rows cave-rows)
