;;;; package.lisp - the DEV.IRQ.EIOINTC package: Loongson's extended I/O interrupt controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.irq.eiointc
  (:use :cl :core :lib :dev)
  (:export
    #:+eiointc-irqs+ #:eiointc #:make-eiointc #:eiointc-reset #:eiointc-read #:eiointc-write
    #:eiointc-set-irq #:eiointc-virt-features #:eiointc-virt-config #:eiointc-virt-configure))
