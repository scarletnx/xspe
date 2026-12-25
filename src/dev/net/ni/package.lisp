;;;; package.lisp - the DEV.NET.NI package: DEC SGEC (NICSR0..15) and DEBNA/DEBNI VAXBI Ethernet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.net.ni
  (:use :cl :core :lib :dev)
  (:export
    ;; SGEC (NICSR0..NICSR15)
    #:ni #:make-ni #:ni-reset #:ni-read #:ni-write
    #:ni-read-part #:ni-write-part #:ni-tick #:ni-irq-p #:ni-irq-vec
    #:ni-set-mac #:ni-receive #:ni-dma-read8 #:ni-dma-write8 #:ni-tx-hook
    #:ni-tx-buf #:ni-tx-frames #:ni-rx-frames
    ;; DEBNA / DEBNI VAXBI Ethernet
    #:debna #:make-debna #:debna-reset #:debna-read #:debna-write
    #:debna-read-part #:debna-write-part #:debna-tick #:debna-irq-p #:debna-irq-vec
    #:debna-set-mac #:debna-receive #:debna-dma-read8 #:debna-dma-write8 #:debna-tx-hook
    #:debna-tx-buf #:debna-tx-frames #:debna-rx-frames))
