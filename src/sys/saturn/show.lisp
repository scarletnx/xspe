;;;; show.lisp - Saturn VDP1/VDP2 picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

;; the picture of src/isa/satvdp/vdp2.lisp, run by the graphics chip on what the vertical blank found (vdp.lisp)
(define-picture-show saturn-show (saturn-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::satvdp-vdp2-nodes :rows vdp2-picture-rows)
