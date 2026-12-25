;;;; package.lisp - the DEV.STORAGE.RF11 package: DEC RF11 (RS11) and RC11 (RS64) fixed-head disk controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.rf11
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    ;; RF11 (RS11)
    #:rf11 #:make-rf11 #:rf11-reset #:rf11-read #:rf11-write
    #:rf11-read-part #:rf11-write-part #:rf11-tick #:rf11-irq-p
    #:rf11-attach #:rf11-detach #:rf11-set-platters #:rf11-set-wp
    #:rf11-dma-read8 #:rf11-dma-write8
    ;; RC11 (RS64)
    #:rc11 #:make-rc11 #:rc11-reset #:rc11-read #:rc11-write
    #:rc11-read-part #:rc11-write-part #:rc11-tick #:rc11-irq-p
    #:rc11-attach #:rc11-detach #:rc11-set-platters #:rc11-set-wp
    #:rc11-dma-read8 #:rc11-dma-write8))
