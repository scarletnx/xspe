;;;; package.lisp - the DEV.NET.DMC11 package: DEC DMC11/DMR11 DDCMP link and DUP11/KMC11 synchronous serial.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.net.dmc11
  (:use :cl :core :lib :dev)
  (:export
    ;; DMC11 / DMR11
    #:dmc11 #:make-dmc11 #:dmc11-reset #:dmc11-read #:dmc11-write
    #:dmc11-read-part #:dmc11-write-part #:dmc11-tick #:dmc11-irq-p
    #:dmc11-receive #:dmc11-dma-read8 #:dmc11-dma-write8 #:dmc11-tx-hook
    #:dmc11-tx-buf #:dmc11-tx-frames #:dmc11-rx-frames
    ;; DUP11 / KMC11
    #:dup11 #:make-dup11 #:dup11-reset #:dup11-read #:dup11-write
    #:dup11-read-part #:dup11-write-part #:dup11-tick #:dup11-irq-p
    #:dup11-receive-byte #:dup11-tx-hook))
