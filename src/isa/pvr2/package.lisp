;;;; package.lisp - the ISA.PVR2 package: how the PowerVR2 (CLX2) draws a triangle, as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.pvr2
  (:use :cl :core)
  (:export
    ;; the machine (state.lisp)
    #:pv #:make-pv #:pv-p #:+pv-vram-at+ #:+pv-depths+
    #:pv-pal #:pv-zbuf #:pv-vx #:pv-vy #:pv-vz #:pv-vu #:pv-vv #:pv-vc #:pv-vo
    #:pv-isp #:pv-tsp #:pv-tcw #:pv-list #:pv-textured #:pv-offset
    #:pv-fb-w-ctrl #:pv-fb-w-linestride #:pv-fb-w-sof1 #:pv-text-control #:pv-pal-ram-ctrl #:pv-pt-alpha-ref
    #:pv-wide #:pv-high
    ;; the drawing (prim.lisp)
    #:pv-triangle #:pv-fill #:pv-background #:pv-texture-base #:pv-texel #:pv-texel-there #:pv-level-setup #:pv-level-texel))
