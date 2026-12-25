;;;; package.lisp - the DEV.STORAGE.TMSCP package: DEC TMSCP / TQK50 / TQK70 / TU81 / TK50 / TK70 tape controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.tmscp
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    #:+tmscp-tk50+ #:+tmscp-tk70+ #:+tmscp-tu81+
    #:tmscp #:make-tmscp #:tmscp-reset #:tmscp-read #:tmscp-write
    #:tmscp-read-part #:tmscp-write-part #:tmscp-tick #:tmscp-irq-p
    #:tmscp-irq-vec #:tmscp-set-type #:tmscp-attach #:tmscp-detach
    #:tmscp-set-wp #:tmscp-rewind
    #:tmscp-dma-read8 #:tmscp-dma-write8))
