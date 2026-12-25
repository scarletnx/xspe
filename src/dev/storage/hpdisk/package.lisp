;;;; package.lisp - the DEV.STORAGE.HPDISK package: HP 2100/1000/3000 13037/13210/CS80/13181 controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.hpdisk
  (:use :cl :core :lib :dev)
  (:export
    #:+hpdisk-13037+ #:+hpdisk-13210+ #:+hpdisk-cs80+ #:+hpdisk-13181+
    #:+hp-io-stc+ #:+hp-io-clc+ #:+hp-io-stf+ #:+hp-io-clf+
    #:+hp-io-sfs+ #:+hp-io-sfc+ #:+hp-io-ota+ #:+hp-io-lia+ #:+hp-io-mia+
    #:hpdisk #:make-hpdisk #:hpdisk-reset #:hpdisk-read #:hpdisk-write
    #:hpdisk-tick #:hpdisk-irq-p
    #:hpdisk-io-op #:hpdisk-set-model #:hpdisk-set-select-code
    #:hpdisk-ctl-p #:hpdisk-flg-p #:hpdisk-srq-p
    #:hpdisk-buf-get #:hpdisk-buf-set #:hpdisk-tape-get #:hpdisk-tape-set))
