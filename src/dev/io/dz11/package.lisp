;;;; package.lisp - the DEV.IO.DZ11 package: DEC DZ11 / DZV11 / DZQ11 asynchronous multiplexer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.dz11
  (:use :cl :core :lib :dev)
  (:export
    #:+dz-err-oerr+ #:+dz-err-ferr+ #:+dz-err-perr+
    #:dz11 #:make-dz11 #:dz11-reset #:dz11-read #:dz11-write #:dz11-tick #:dz11-irq-p
    #:dz11-rx-irq-p #:dz11-tx-irq-p
    #:dz11-set-lines #:dz11-receive #:dz11-take-tx #:dz11-set-modem #:dz11-silo-count))
