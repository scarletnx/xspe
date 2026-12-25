;;;; package.lisp - the DEV.NET.DEUNA package: DEC DEUNA / DELUA UNIBUS Ethernet controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.net.deuna
  (:use :cl :core :lib :dev)
  (:export
    #:deuna #:make-deuna #:deuna-reset #:deuna-read #:deuna-write
    #:deuna-read-part #:deuna-write-part #:deuna-tick #:deuna-irq-p
    #:deuna-set-delua #:deuna-set-mac #:deuna-receive
    #:deuna-dma-read8 #:deuna-dma-write8 #:deuna-tx-hook
    #:deuna-tx-buf #:deuna-tx-frames #:deuna-rx-frames))
