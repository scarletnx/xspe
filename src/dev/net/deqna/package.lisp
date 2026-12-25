;;;; package.lisp - the DEV.NET.DEQNA package: DEC DEQNA / DELQA Q-bus Ethernet controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.net.deqna
  (:use :cl :core :lib :dev)
  (:export
    #:deqna #:make-deqna #:deqna-reset #:deqna-read #:deqna-write
    #:deqna-read-part #:deqna-write-part #:deqna-tick #:deqna-irq-p
    #:deqna-irq-vec #:deqna-set-delqa #:deqna-set-mac #:deqna-receive
    #:deqna-dma-read8 #:deqna-dma-write8 #:deqna-tx-hook
    #:deqna-tx-buf #:deqna-tx-frames #:deqna-rx-frames))
