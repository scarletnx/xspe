;;;; n800.lisp - Nokia N800 Internet Tablet (TI OMAP2420, ARM1136JF-S) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Texas Instruments OMAP2420 Technical Reference Manual [OMAP2420-TRM];
;;;; QEMU n800 defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel n800 :family pxaomap :role :machine
  :doc "Nokia N800 (n800): TI OMAP2420 ARM1136JF-S, 128 MiB SDRAM, OMAP2 INTC, UART1, GPTimer1"
  :features (:omap2)
  :ram-base #x80000000
  :ram-size #x08000000
  :flash-base 0
  :flash-size 0
  :load-offset #x00008000
  :ic-base #x480FE000
  :uart-base #x4806A000
  :uart-irq 72
  :uart-kind 0
  :timer-base #x48028000
  :timer-irq 37
  :gpio-base #x48018000
  :cpu-hz 330000000)
