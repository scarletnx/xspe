;;;; package.lisp - the DEV.IO.I8251 package: Intel 8251 / 8251A USART.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.i8251
  (:use :cl :core :lib :dev)
  (:export
    #:+i8251-st-txrdy+ #:+i8251-st-rxrdy+ #:+i8251-st-txe+ #:+i8251-st-pe+
    #:+i8251-st-oe+ #:+i8251-st-fe+ #:+i8251-st-syndet+ #:+i8251-st-dsr+
    #:+i8251-cmd-txen+ #:+i8251-cmd-dtr+ #:+i8251-cmd-rxe+ #:+i8251-cmd-sbrk+
    #:+i8251-cmd-er+ #:+i8251-cmd-rts+ #:+i8251-cmd-ir+ #:+i8251-cmd-eh+
    #:i8251 #:make-i8251 #:i8251-reset #:i8251-read #:i8251-write
    #:i8251-tick #:i8251-irq-p
    #:i8251-receive #:i8251-take-tx #:i8251-set-dsr #:i8251-set-errors
    #:i8251-set-irq-mask #:i8251-dtr-p #:i8251-rts-p #:i8251-sync-mode-p
    #:i8251-status #:i8251-mode-reg #:i8251-cmd-reg))
