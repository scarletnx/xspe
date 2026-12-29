;;;; package.lisp - the DEV.IRQ.LAIPI package: a Loongson core's interprocessor interrupts and mailboxes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.irq.laipi
  (:use :cl :core :lib :dev)
  (:export
    #:laipi #:make-laipi #:laipi-reset #:laipi-read #:laipi-write #:laipi-raise
    #:laipi-send-core #:laipi-send-vector #:laipi-send-merge))
