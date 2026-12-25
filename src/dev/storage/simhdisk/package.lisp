;;;; package.lisp - the DEV.STORAGE.SIMHDISK package: S-100, Intel MDS & DEC PDP-8/10 disk controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.simhdisk
  (:use :cl :core :lib :dev)
  (:export
    #:+simhdisk-88dcdd+ #:+simhdisk-88hdsk+ #:+simhdisk-tarbell+ #:+simhdisk-isbc202+
    #:+simhdisk-rk8e+ #:+simhdisk-rf08+ #:+simhdisk-rh20+
    #:+rk8e-dskp+ #:+rk8e-dclr+ #:+rk8e-dlag+ #:+rk8e-dlca+ #:+rk8e-drst+ #:+rk8e-dldc+ #:+rk8e-dman+
    #:simhdisk #:make-simhdisk #:simhdisk-reset #:simhdisk-read #:simhdisk-write
    #:simhdisk-tick #:simhdisk-irq-p
    #:simhdisk-set-mode #:simhdisk-set-wp
    #:simhdisk-88dcdd-read #:simhdisk-88dcdd-write
    #:simhdisk-tarbell-read #:simhdisk-tarbell-write
    #:simhdisk-isbc-read #:simhdisk-isbc-write
    #:simhdisk-rk8e-iot #:simhdisk-rh20-read #:simhdisk-rh20-write
    #:simhdisk-buf-get #:simhdisk-buf-set))
