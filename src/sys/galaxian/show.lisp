;;;; show.lisp - Galaxian screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.galaxian)

;; the picture of src/isa/galaxvid/screen.lisp, run by the graphics chip on what each line saw (video.lisp)
(define-picture-show gx-show (gx-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::galaxvid-screen-nodes :rows gx-vid-rows)
