;;;; package.lisp - the DEV.IO.PC11 package: DEC PC11 / PR11 paper-tape reader and punch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.pc11
  (:use :cl :core :lib :dev)
  (:export
    #:+pc11-buf-size+
    #:pc11 #:make-pc11 #:pc11-reset #:pc11-read #:pc11-write #:pc11-tick #:pc11-irq-p
    #:pc11-reader-irq-p #:pc11-punch-irq-p
    #:pc11-attach-reader #:pc11-feed-reader #:pc11-rewind-reader #:pc11-reader-rem
    #:pc11-attach-punch #:pc11-take-punched #:pc11-punch-count #:pc11-set-delays))
