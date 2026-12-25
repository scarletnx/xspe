;;;; package.lisp - the DEV.STORAGE.TU58 package: DEC TU58 DECtape II and TC11/TU56 DECtape controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.tu58
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    ;; TU58 DECtape II (RSP serial packet tape)
    #:tu58 #:make-tu58 #:tu58-reset #:tu58-read #:tu58-write
    #:tu58-read-part #:tu58-write-part #:tu58-tick #:tu58-irq-p
    #:tu58-attach #:tu58-detach #:tu58-set-wp
    #:tu58-send-byte #:tu58-recv-byte #:tu58-rx-ready-p
    ;; TC11 / TU56 classic DECtape
    #:tc11 #:make-tc11 #:tc11-reset #:tc11-read #:tc11-write
    #:tc11-read-part #:tc11-write-part #:tc11-tick #:tc11-irq-p
    #:tc11-attach #:tc11-detach #:tc11-set-wp
    #:tc11-dma-read8 #:tc11-dma-write8))
