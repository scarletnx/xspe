;;;; package.lisp - the DEV.STORAGE.HT11 package: DEC MASSBUS TM02/TM03/TU16/TE16/TU45/TU77/TU78 tape controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.ht11
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    #:+ht-tu16+ #:+ht-te16+ #:+ht-tu45+ #:+ht-tu77+ #:+ht-tu78+
    #:ht11 #:make-ht11 #:ht11-reset #:ht11-read #:ht11-write
    #:ht11-read-part #:ht11-write-part #:ht11-tick #:ht11-irq-p
    #:ht11-set-rh70 #:ht11-attach #:ht11-detach #:ht11-set-wp #:ht11-rewind
    #:ht11-dma-read8 #:ht11-dma-write8))
