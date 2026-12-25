;;;; package.lisp - the DEV.BUS.SBI package: DEC VAX SBI / CMI / VAXBI / XMI / CQBIC adapters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.sbi
  (:use :cl :core :lib :dev)
  (:export
    #:+sbi-kind-sbi+ #:+sbi-kind-cmi+ #:+sbi-kind-vaxbi+ #:+sbi-kind-xmi+ #:+sbi-kind-cqbic+
    #:+nexus-mem+ #:+nexus-mba+ #:+nexus-uba+ #:+nexus-bi-cpu+ #:+nexus-xmi-mem+
    #:sbi #:make-sbi #:sbi-reset #:sbi-read #:sbi-write #:sbi-tick #:sbi-irq-p
    #:sbi-set-kind #:sbi-attach-nexus #:sbi-nexus-csr #:sbi-record-fault
    #:sbi-cqbic-read #:sbi-cqbic-write #:sbi-cqbic-translate
    #:sbi-console-rx #:sbi-console-take-tx #:sbi-raise-ipir))
