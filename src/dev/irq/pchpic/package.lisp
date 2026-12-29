;;;; package.lisp - the DEV.IRQ.PCHPIC package: the LS7A bridge's interrupt controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.irq.pchpic
  (:use :cl :core :lib :dev)
  (:export
    #:+pchpic-irqs+ #:pchpic #:make-pchpic #:pchpic-reset #:pchpic-read #:pchpic-write
    #:pchpic-set-irq #:pchpic-take-raised #:pchpic-take-lowered))
