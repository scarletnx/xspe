;;;; package.lisp - the ISA.SATVDP package: what the Saturn's two video display processors draw, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.satvdp
  (:use :cl :core)
  (:export
    ;; the VDP2's picture (vdp2.lisp)
    #:vdp2 #:make-vdp2 #:vdp2-step
    ;; what the VDP1 draws (vdp1.lisp)
    #:vdp1 #:make-vdp1 #:vdp1-local-x #:vdp1-local-y #:vdp1-clip-x #:vdp1-clip-y
    #:vdp1-uclip-x0 #:vdp1-uclip-y0 #:vdp1-uclip-x1 #:vdp1-uclip-y1 #:vdp1-tvmr
    #:vdp1-erase #:vdp1-erase-rect #:vdp1-erase-rect-at #:vdp1-polygon #:vdp1-sprite
    #:vdp1-normal-sprite #:vdp1-quad-polygon
    #:vdp1-scaled-sprite #:vdp1-distorted-sprite #:vdp1-polyline #:vdp1-line))
