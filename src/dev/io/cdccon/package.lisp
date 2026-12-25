;;;; package.lisp - the DEV.IO.CDCCON package: CDC DD60/6602/6612 console & 405/415/512/580 peripherals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.cdccon
  (:use :cl :core :lib :dev)
  (:export
    #:+cdccon-dev-crt+ #:+cdccon-dev-cdr+ #:+cdccon-dev-cdp+ #:+cdccon-dev-lpt+
    #:+dd60-fn-left+ #:+dd60-fn-right+ #:+dd60-fn-small+ #:+dd60-fn-med+ #:+dd60-fn-large+
    #:+dd60-fn-dot+ #:+dd60-fn-char+ #:+dd60-fn-kbd+
    #:cdccon #:make-cdccon #:cdccon-reset #:cdccon-read #:cdccon-write
    #:cdccon-tick #:cdccon-irq-p
    #:cdccon-func #:cdccon-in12 #:cdccon-out12
    #:cdccon-key-push #:cdccon-draw-count #:cdccon-draw-get #:cdccon-draw-clear
    #:cdccon-card-push #:cdccon-card-pop #:cdccon-lpt-take))
