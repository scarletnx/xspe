;;;; package.lisp - the DEV.IO.IBM1403 package: IBM 1403/3211 line printer & 2540/2501/3505/3525 card reader/punch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.ibm1403
  (:use :cl :core :lib :dev)
  (:export
    #:+ibm1403-dev-lpr+ #:+ibm1403-dev-cdr+ #:+ibm1403-dev-cdp+
    #:+lpr-ccw-write-nosp+ #:+lpr-ccw-write-sp1+ #:+lpr-ccw-write-sp2+ #:+lpr-ccw-write-sp3+
    #:+lpr-ccw-sp1-imm+ #:+lpr-ccw-sp2-imm+ #:+lpr-ccw-sp3-imm+
    #:+lpr-ccw-skip-ch1+ #:+lpr-ccw-skip-ch1-imm+
    #:+lpr-ccw-load-fcb+ #:+lpr-ccw-load-ucs+ #:+lpr-ccw-fold+ #:+lpr-ccw-unfold+
    #:+cdr-ccw-read+ #:+cdr-ccw-read-s1+ #:+cdr-ccw-read-s2+ #:+cdr-ccw-feed+
    #:+cdp-ccw-write+ #:+cdp-ccw-write-s1+ #:+cdp-ccw-write-s2+
    #:ibm1403 #:make-ibm1403 #:ibm1403-reset #:ibm1403-read #:ibm1403-write
    #:ibm1403-tick #:ibm1403-irq-p
    #:ibm1403-ccw #:ibm1403-set-fcb #:ibm1403-lpr-take-byte #:ibm1403-lpr-line-no
    #:ibm1403-cdr-push-card #:ibm1403-cdr-count #:ibm1403-cdp-pop-card #:ibm1403-cdp-count
    #:ibm1403-buf-get #:ibm1403-buf-set
    #:ibm1403-ebcdic-to-hollerith #:ibm1403-hollerith-to-ebcdic))
