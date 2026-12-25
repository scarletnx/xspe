;;;; package.lisp - the DEV.IO.CR11 package: DEC CR11/CD11 card reader and LP11/LPV11 line printer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.cr11
  (:use :cl :core :lib :dev)
  (:export
    #:+cr11-cols+ #:+cr11-max-cards+ #:+lp11-cols+
    #:cr11 #:make-cr11 #:cr11-reset #:cr11-read #:cr11-write #:cr11-tick #:cr11-irq-p
    #:cr11-set-cd11 #:cr11-load-col #:cr11-commit-card #:cr11-cards-rem
    #:cr11-ascii-to-hollerith #:cr11-compress-hollerith
    #:cr11-lp-take-char #:cr11-lp-set-online #:cr11-lp-irq-p
    #:lp11 #:make-lp11 #:lp11-reset #:lp11-read #:lp11-write #:lp11-tick #:lp11-irq-p
    #:lp11-take-char #:lp11-set-online #:lp11-set-delay #:lp11-col #:lp11-pages))
