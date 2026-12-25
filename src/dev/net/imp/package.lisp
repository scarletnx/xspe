;;;; package.lisp - the DEV.NET.IMP package: BBN 1822 ARPANET IMP host interface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.net.imp
  (:use :cl :core :lib :dev)
  (:export
    ;; 1822 Message Type constants
    #:+imp-msg-regular+ #:+imp-msg-err-ldr+ #:+imp-msg-going-down+
    #:+imp-msg-nop+ #:+imp-msg-rfnm+ #:+imp-msg-dead-host+
    #:+imp-msg-dest-unreach+ #:+imp-msg-err-data+ #:+imp-msg-incomplete+
    #:+imp-msg-reset+
    ;; Struct & public API
    #:imp #:make-imp #:imp-reset #:imp-read #:imp-write
    #:imp-read-part #:imp-write-part #:imp-tick #:imp-irq-p
    #:imp-set-imp-ready #:imp-set-loopback #:imp-set-auto-rfnm
    #:imp-host-ready-p #:imp-imp-ready-p #:imp-rx-ready-p
    #:imp-receive #:imp-pio-send-word #:imp-pio-recv-word #:imp-pio-eom
    #:imp-dma-read8 #:imp-dma-write8 #:imp-tx-hook
    #:imp-tx-buf #:imp-tx-msgs #:imp-rx-msgs))
