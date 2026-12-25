;;;; package.lisp - the DEV.STORAGE.RX11 package: DEC RX11/RXV11 (RX01) and RX211/RXV21 (RX02) floppy controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.rx11
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    ;; RX11 / RXV11 (RX01 single-density PIO)
    #:rx11 #:make-rx11 #:rx11-reset #:rx11-read #:rx11-write
    #:rx11-read-part #:rx11-write-part #:rx11-tick #:rx11-irq-p
    #:rx11-attach #:rx11-detach #:rx11-set-wp
    ;; RX211 / RXV21 (RX02 double-density DMA)
    #:rx211 #:make-rx211 #:rx211-reset #:rx211-read #:rx211-write
    #:rx211-read-part #:rx211-write-part #:rx211-tick #:rx211-irq-p
    #:rx211-attach #:rx211-detach #:rx211-set-wp #:rx211-set-density
    #:rx211-dma-read8 #:rx211-dma-write8))
