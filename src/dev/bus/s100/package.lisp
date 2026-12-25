;;;; package.lisp - the DEV.BUS.S100 package: IEEE-696 / Altair S-100 bus backplane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.s100
  (:use :cl :core :lib :dev)
  (:export
    #:+s100-led-inte+ #:+s100-led-prot+ #:+s100-led-memr+ #:+s100-led-inp+
    #:+s100-led-m1+ #:+s100-led-out+ #:+s100-led-hlta+ #:+s100-led-stack+
    #:+s100-led-wo+ #:+s100-led-int+ #:+s100-led-wait+ #:+s100-led-hlda+
    #:s100 #:*s100* #:make-s100 #:s100-reset #:s100-read #:s100-write
    #:s100-tick #:s100-irq-p
    #:s100-io-read8 #:s100-io-write8
    #:s100-mem-read8 #:s100-mem-write8 #:s100-mem-read16 #:s100-mem-write16
    #:s100-set-port-tag #:s100-port-tag #:s100-port-read #:s100-port-write
    #:s100-set-bank #:s100-set-page-bank #:s100-translate-addr
    #:s100-set-phantom #:s100-rom-load #:s100-ram-get #:s100-ram-set
    #:s100-vi-raise #:s100-vi-clear #:s100-vi-ack #:s100-vi-eoi #:s100-vi-set-vec
    #:s100-set-sense #:s100-panel-examine #:s100-panel-deposit
    #:s100-panel-run #:s100-panel-stop))
