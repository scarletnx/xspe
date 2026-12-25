;;;; package.lisp - the DEV.BUS.MASSBUS package: DEC RH11 / RH70 / RH780 MASSBUS adapter (MBA).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.massbus
  (:use :cl :core :lib :dev)
  (:export
    #:+mba-rh11+ #:+mba-rh70+ #:+mba-rh780+ #:+mba-units+
    #:massbus #:make-massbus #:massbus-reset #:massbus-read #:massbus-write #:massbus-tick #:massbus-irq-p
    #:massbus-set-variant #:massbus-attach-drive #:massbus-detach-drive #:massbus-selected-unit
    #:massbus-set-attention #:massbus-clear-attention #:massbus-drive-present-p
    #:massbus-pending-cmd #:massbus-complete-cmd
    #:massbus-dma-addr #:massbus-dma-read16 #:massbus-dma-write16 #:massbus-dma-step
    #:massbus-rh780-read #:massbus-rh780-write #:massbus-rh780-translate))
