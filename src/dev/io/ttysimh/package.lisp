;;;; package.lisp - the DEV.IO.TTYSIMH package: classic minicomputer TTY/PTR/PTP/LPT/CDR device block.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.ttysimh
  (:use :cl :core :lib :dev)
  (:export
    #:+ttysimh-channels+
    #:+ttysimh-tti+ #:+ttysimh-tto+ #:+ttysimh-ptr+ #:+ttysimh-ptp+ #:+ttysimh-lpt+ #:+ttysimh-cdr+
    #:+tty-st-done+ #:+tty-st-busy+ #:+tty-st-ie+ #:+tty-st-avail+
    #:ttysimh #:make-ttysimh #:ttysimh-reset #:ttysimh-read #:ttysimh-write
    #:ttysimh-tick #:ttysimh-irq-p
    #:ttysimh-start #:ttysimh-clear-flag #:ttysimh-set-flag #:ttysimh-set-ie
    #:ttysimh-set-delay #:ttysimh-skip-flag-p #:ttysimh-busy-p
    #:ttysimh-in-byte #:ttysimh-out-byte
    #:ttysimh-feed-input #:ttysimh-take-output #:ttysimh-queue-count))
