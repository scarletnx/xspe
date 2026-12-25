;;;; package.lisp - the DEV.STORAGE.RL11 package: DEC RL11 / RLV11 / RLV12 cartridge disk controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.rl11
  (:use :cl :core :lib :dev :dev.storage.blk)
  (:export
    #:+rl-type-rl01+ #:+rl-type-rl02+
    #:rl11 #:make-rl11 #:rl11-reset #:rl11-read #:rl11-write
    #:rl11-read-part #:rl11-write-part #:rl11-tick #:rl11-irq-p
    #:rl11-set-rlv12 #:rl11-attach #:rl11-detach #:rl11-set-wp
    #:rl11-dma-read8 #:rl11-dma-write8))
