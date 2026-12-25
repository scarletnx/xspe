;;;; cheetah.lisp - Palm Tungsten|E Cheetah (TI OMAP310, ARM925T) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Texas Instruments OMAP310/OMAP1510 Technical Reference Manual [OMAP310-TRM];
;;;; QEMU cheetah defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel cheetah :family pxaomap :role :machine
  :doc "Palm Tungsten|E (cheetah): TI OMAP310 ARM925T, 32 MiB SDRAM, OMAP1 INTC, UART1, MPU Timer"
  :features (:omap1)
  :ram-base #x10000000
  :ram-size #x02000000
  :flash-base #x00000000
  :flash-size #x00400000
  :load-offset #x00008000
  :ic-base #xFFFECB00
  :uart-base #xFFFB0000
  :uart-irq 14
  :uart-kind 0
  :timer-base #xFFFEC500
  :timer-irq 26
  :gpio-base #xFFFCE000
  :cpu-hz 126000000)
