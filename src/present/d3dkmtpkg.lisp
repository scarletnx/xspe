;;;; d3dkmtpkg.lisp - the PRESENT package of a build whose GPU host is Windows WDDM D3DKMT (XSPE_GPU=d3dkmt_nv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present
  (:use :cl :core :hostisa.d3dkmt :hostisa.d3dkmt.nv)
  (:export
    ;; the presenter (d3dkmtframe.lisp)
    #:present-open #:present-close #:present-poll #:present-video-mode
    #:present-clear #:present-skip #:present-pair-summary
    ;; pictures a machine makes itself
    #:present-picture #:present-picture-put #:present-picture-guest #:present-show #:present-show-black
    #:present-shot
    ;; compute rasterizer fallback (noraster.lisp)
    #:present-raster-open #:present-raster-draw #:present-raster-upload-begin #:present-raster-upload
    #:present-raster-show #:present-raster-read #:present-raster-put16 #:present-raster-get
    #:present-raster-want-x #:present-raster-want-y #:present-raster-want-w #:present-raster-want-h
    ;; the platform's screen (vdhosts.lisp)
    #:host-scr-open #:host-scr-begin #:host-scr-put #:host-scr-show #:host-scr-poll #:host-scr-dump #:host-scr-close
    ;; what the run layer's title reads (vdhosts.lisp + d3dkmtframe.lisp)
    #:host-vkp-title #:host-vkp-title-fact #:*present*
    #:pr-open #:pr-frames #:pr-draws #:pr-skipped #:pr-uploads))
