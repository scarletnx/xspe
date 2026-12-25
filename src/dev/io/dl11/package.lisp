;;;; package.lisp - the DEV.IO.DL11 package: DEC DL11 / KL11 / DLV11 serial interface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.dl11
  (:use :cl :core :lib :dev)
  (:export
    #:+dl-err-perr+ #:+dl-err-ferr+ #:+dl-err-ovr+
    #:dl11 #:make-dl11 #:dl11-reset #:dl11-read #:dl11-write #:dl11-tick #:dl11-irq-p
    #:dl11-rx-irq-p #:dl11-tx-irq-p
    #:dl11-receive #:dl11-receive-break #:dl11-take-tx
    #:dl11-rx-count #:dl11-tx-count #:dl11-set-modem #:dl11-set-tx-delay))
