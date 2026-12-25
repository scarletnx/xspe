;;;; package.lisp - the DEV.TIMER.KW11 package: DEC KW11-L, KW11-P, and VAX ICCS/TODR clocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.timer.kw11
  (:use :cl :core :lib :dev)
  (:export
    #:kw11 #:make-kw11 #:kw11-reset #:kw11-read #:kw11-write #:kw11-tick #:kw11-irq-p
    #:kw11-vax-read #:kw11-vax-write
    #:kw11-set-freq #:kw11-set-todr #:kw11-ext-pulse
    #:kw11-lks-irq-p #:kw11-p-irq-p #:kw11-iccs-irq-p))
