;;;; show.lisp - NEC PC-FX 256x240 picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

;; the picture of src/isa/huc6270/vdc.lisp, run by the graphics chip on what each line saw (vdc.lisp)
(define-picture-show pcfx-show (pcfx-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::huc6270-vdc-pair-nodes :rows vce-rows)
