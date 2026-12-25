;;;; package.lisp - the DEV.BUS.UNIBUS package: DEC UNIBUS & Q-bus adapter (UBA/QBA).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.unibus
  (:use :cl :core :lib :dev)
  (:export
    #:+unibus-mode-18+ #:+unibus-mode-pdp70+ #:+unibus-mode-dw780+ #:+unibus-mode-qbus22+
    #:+unibus-iopage-18+ #:+unibus-iopage-22+ #:+unibus-iopage-size+
    #:unibus #:make-unibus #:unibus-reset #:unibus-read #:unibus-write #:unibus-tick #:unibus-irq-p
    #:unibus-set-mode #:unibus-umr-read #:unibus-umr-write #:unibus-qmr-read #:unibus-qmr-write
    #:unibus-iopage-p #:unibus-iopage-offset
    #:unibus-attach-window #:unibus-find-window
    #:unibus-dma-translate #:unibus-dma-read8 #:unibus-dma-read16 #:unibus-dma-write8 #:unibus-dma-write16
    #:unibus-irq-raise #:unibus-irq-clear #:unibus-irq-level #:unibus-irq-ack
    #:unibus-set-power #:unibus-bpok-p #:unibus-dclo-p #:unibus-aclo-p))
