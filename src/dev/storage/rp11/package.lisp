;;;; package.lisp - the DEV.STORAGE.RP11 package: DEC RP11 and MASSBUS RP/RM disk controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.rp11
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    ;; MASSBUS drive types
    #:+rp-type-rp04+ #:+rp-type-rp05+ #:+rp-type-rp06+ #:+rp-type-rp07+
    #:+rp-type-rm02+ #:+rp-type-rm03+ #:+rp-type-rm05+ #:+rp-type-rm80+
    ;; MASSBUS RP/RM controller
    #:rp11 #:make-rp11 #:rp11-reset #:rp11-read #:rp11-write
    #:rp11-read-part #:rp11-write-part #:rp11-tick #:rp11-irq-p
    #:rp11-attach #:rp11-detach #:rp11-set-wp #:rp11-set-rh70
    #:rp11-dma-read8 #:rp11-dma-write8
    ;; Classic RP11-C (RP02/RP03)
    #:+rp11c-type-rp02+ #:+rp11c-type-rp03+
    #:rp11c #:make-rp11c #:rp11c-reset #:rp11c-read #:rp11c-write
    #:rp11c-read-part #:rp11c-write-part #:rp11c-tick #:rp11c-irq-p
    #:rp11c-attach #:rp11c-detach #:rp11c-set-wp
    #:rp11c-dma-read8 #:rp11c-dma-write8))
