;;;; package.lisp - the DEV.STORAGE.DGDISK package: Data General Nova/Eclipse DKP/DKC/DP/MTA controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.dgdisk
  (:use :cl :core :lib :dev)
  (:export
    #:+dgdisk-dkp+ #:+dgdisk-dkc+ #:+dgdisk-dp+ #:+dgdisk-mta+
    #:+dg-io-nio+ #:+dg-io-dia+ #:+dg-io-doa+ #:+dg-io-dib+ #:+dg-io-dob+ #:+dg-io-dic+ #:+dg-io-doc+
    #:+dg-pulse-n+ #:+dg-pulse-s+ #:+dg-pulse-c+ #:+dg-pulse-p+
    #:dgdisk #:make-dgdisk #:dgdisk-reset #:dgdisk-read #:dgdisk-write
    #:dgdisk-tick #:dgdisk-irq-p
    #:dgdisk-dio #:dgdisk-set-mode #:dgdisk-set-int-disable #:dgdisk-set-dma-en
    #:dgdisk-busy-p #:dgdisk-done-p
    #:dgdisk-buf-get #:dgdisk-buf-set #:dgdisk-tape-get #:dgdisk-tape-set))
