;;;; show.lisp - CPS-1 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cps1)

;; a graphics chip draws the same picture by the layers' instructions (src/isa/cpsa/cps1.lisp)
(define-picture-show cps1-show (cps1-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::cpsa-cps1-nodes :rows cps-rows)
