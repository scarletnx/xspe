;;;; package.lisp - the DEV.VIDEO.CGA package: IBM's Color/Graphics and Monochrome Display Adapters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.video.cga
  (:use :cl :core :lib)
  (:export
    #:cga #:make-cga #:cga-reset #:cga-mono #:cga-now #:cga-mode #:cga-font #:+cga-font-bytes+
    #:cga-window-p #:cga-mem-read #:cga-mem-write #:cga-port-p #:cga-port-read #:cga-port-write
    #:cga-text-p #:cga-cols #:cga-cell #:cga-size #:cga-pixel))
