;;;; show.lisp - TKG4 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dkong)

;; the picture of src/isa/dkongvid/screen.lisp, run by the graphics chip on what each line saw (video.lisp)
(define-picture-show dk-show (dk-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::dkongvid-screen-nodes :rows dk-vid-rows)
