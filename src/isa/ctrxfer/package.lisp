;;;; package.lisp - the ISA.CTRXFER package: what the 3DS's memory fill and transfer engines do, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ctrxfer
  (:use :cl :core)
  (:export
    #:xfer-at #:make-xfer-at #:xfer-at-step #:at-in-w #:at-out-w #:at-out-h #:at-bpp-in #:at-bpp-out #:at-skew #:at-hs
    #:at-vs #:at-x #:at-y #:at-src #:at-dst #:+src-linear+ #:+src-tiled+ #:+dst-linear+ #:+dst-tiled+
    #:xfer #:make-xfer #:xfer-step #:xf-raw0 #:xf-raw1 #:xf-raw2 #:xf-raw3 #:xf-value #:+take+ #:+average+ #:+make+
    #:xfer-at-loops-load #:xfer-at-loops-run #:xfer-at-loops-at #:xfer-loops-load #:xfer-loops-run #:xfer-loops-at
    #:src #:dst #:x #:y #:raw0 #:raw1 #:raw2 #:raw3 #:value
    #:xcopy #:make-xcopy #:xcopy-step #:xc-at #:xc-in-width #:xc-in-gap #:xc-out-width #:xc-out-gap #:xc-src #:xc-dst
    #:+copy-place+))
