;;;; package.lisp - the DEV.VIDEO.VT11 package: DEC VT11/VS60, VAXstation QVSS (VCB01), QDSS (VCB02).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.video.vt11
  (:use :cl :core :lib :dev)
  (:export
    ;; VT11 / VS60 vector display processor
    #:+vt-mode-char+ #:+vt-mode-svec+ #:+vt-mode-lvec+ #:+vt-mode-point+
    #:+vt-mode-gx+ #:+vt-mode-gy+ #:+vt-mode-rpoint+
    #:+vt-prim-point+ #:+vt-prim-vector+ #:+vt-prim-char+
    #:vt11 #:make-vt11 #:vt11-reset #:vt11-read #:vt11-write #:vt11-tick #:vt11-irq-p
    #:vt11-step #:vt11-set-lightpen #:vt11-prim-count #:vt11-prim-type
    #:vt11-prim-x0 #:vt11-prim-y0 #:vt11-prim-x1 #:vt11-prim-y1 #:vt11-prim-attr
    #:vt11-clear-prims
    ;; VAXstation QVSS (VCB01) monochrome framebuffer + cursor/mouse/LK201
    #:qvss #:make-qvss #:qvss-reset #:qvss-read #:qvss-write #:qvss-tick #:qvss-irq-p
    #:qvss-set-fb #:qvss-mouse-move #:qvss-kbd-push #:qvss-kbd-take #:qvss-set-freq
    ;; VAXstation QDSS (VCB02) 8-plane Dragon/Adder/Viper framebuffer
    #:qdss #:make-qdss #:qdss-reset #:qdss-read #:qdss-write #:qdss-tick #:qdss-irq-p
    #:qdss-set-fb #:qdss-lut-r #:qdss-lut-g #:qdss-lut-b #:qdss-dma-step #:qdss-set-freq))
