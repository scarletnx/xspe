;;;; package.lisp - the DEV.STORAGE.RK11 package: DEC RK11 (RK05) and RK611/RK711 (RK06/RK07) disk controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.rk11
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    ;; RK11 (RK05)
    #:rk11 #:make-rk11 #:rk11-reset #:rk11-read #:rk11-write
    #:rk11-read-part #:rk11-write-part #:rk11-tick #:rk11-irq-p
    #:rk11-attach #:rk11-detach #:rk11-set-wp
    #:rk11-dma-read8 #:rk11-dma-write8
    ;; RK611 / RK711 (RK06 / RK07)
    #:+hk-type-rk06+ #:+hk-type-rk07+
    #:rk611 #:make-rk611 #:rk611-reset #:rk611-read #:rk611-write
    #:rk611-read-part #:rk611-write-part #:rk611-tick #:rk611-irq-p
    #:rk611-attach #:rk611-detach #:rk611-set-wp
    #:rk611-dma-read8 #:rk611-dma-write8))
