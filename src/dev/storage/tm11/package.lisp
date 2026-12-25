;;;; package.lisp - the DEV.STORAGE.TM11 package: DEC TM11/TU10 and TS11/TSV05/TS05 magnetic tape controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.tm11
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    ;; TM11 / TU10
    #:tm11 #:make-tm11 #:tm11-reset #:tm11-read #:tm11-write
    #:tm11-read-part #:tm11-write-part #:tm11-tick #:tm11-irq-p
    #:tm11-attach #:tm11-detach #:tm11-set-wp #:tm11-rewind
    #:tm11-dma-read8 #:tm11-dma-write8
    ;; TS11 / TSV05 / TS05
    #:ts11 #:make-ts11 #:ts11-reset #:ts11-read #:ts11-write
    #:ts11-read-part #:ts11-write-part #:ts11-tick #:ts11-irq-p
    #:ts11-attach #:ts11-detach #:ts11-set-wp #:ts11-rewind
    #:ts11-dma-read8 #:ts11-dma-write8))
