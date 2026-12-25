;;;; sx1.lisp - Siemens SX1 (TI OMAP310, ARM925T) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Texas Instruments OMAP310/OMAP1510 Technical Reference Manual [OMAP310-TRM];
;;;; QEMU sx1 defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel sx1 :family pxaomap :role :machine
  :doc "Siemens SX1 (sx1): TI OMAP310 ARM925T, 32 MiB SDRAM, OMAP1 INTC, UART1, MPU Timer"
  :features (:omap1)
  :ram-base #x10000000
  :ram-size #x02000000
  :flash-base #x00000000
  :flash-size #x01000000
  :load-offset #x00008000
  :ic-base #xFFFECB00
  :uart-base #xFFFB0000
  :uart-irq 14
  :uart-kind 0
  :timer-base #xFFFEC500
  :timer-irq 26
  :gpio-base #xFFFCE000
  :cpu-hz 120000000)
