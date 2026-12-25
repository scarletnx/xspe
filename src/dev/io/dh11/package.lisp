;;;; package.lisp - the DEV.IO.DH11 package: DEC DH11 / DHU11 / DHV11 / VH11 DMA serial multiplexer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.dh11
  (:use :cl :core :lib :dev)
  (:export
    #:+dh-err-pe+ #:+dh-err-fe+ #:+dh-err-oe+ #:+dh-diag-ok+ #:+dh-diag-skip+
    #:dh11 #:make-dh11 #:dh11-reset #:dh11-read #:dh11-write #:dh11-tick #:dh11-irq-p
    #:dh11-rx-irq-p #:dh11-tx-irq-p
    #:dh11-set-lines #:dh11-receive #:dh11-take-tx #:dh11-set-modem #:dh11-silo-count #:dh11-dma-step))
