;;;; package.lisp - the DEV.BUS.CDCCHAN package: CDC 6000/Cyber 170/180 & 3000/1604 I/O channel controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.cdcchan
  (:use :cl :core :lib :dev)
  (:export
    #:+cdcchan-count+ #:+cdcchan-w12+ #:+cdcchan-w24+ #:+cdcchan-w48+
    #:+cdcchan-st-active+ #:+cdcchan-st-full+ #:+cdcchan-st-flag+
    #:+cdcchan-st-error+ #:+cdcchan-st-parity+ #:+cdcchan-st-irq+
    #:cdcchan #:*cdcchan* #:make-cdcchan #:cdcchan-reset #:cdcchan-read #:cdcchan-write
    #:cdcchan-tick #:cdcchan-irq-p
    #:cdcchan-bus-read32 #:cdcchan-bus-write32
    #:cdcchan-acn #:cdcchan-dcn #:cdcchan-fan #:cdcchan-ian #:cdcchan-oan
    #:cdcchan-dev-put #:cdcchan-dev-take #:cdcchan-set-width #:cdcchan-set-equip
    #:cdcchan-set-flag #:cdcchan-set-irq-en
    #:cdcchan-active-p #:cdcchan-full-p #:cdcchan-empty-p
    #:cdcchan-func-word #:cdcchan-status #:cdcchan-parity))
