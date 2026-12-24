;;;; show.lisp - the Neo Geo's screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.neogeo)

;; a graphics chip draws the same picture by the layers' instructions (src/isa/neolspc/lspc2.lisp)
(define-picture-show neogeo-show (neogeo-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::neolspc-lspc2-nodes :rows lspc-rows)
