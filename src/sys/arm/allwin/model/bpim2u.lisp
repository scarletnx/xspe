;;;; bpim2u.lisp - Banana Pi M2 Ultra (Allwinner R40 sun8i, Cortex-A7x4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Allwinner R40 User Manual [ALLWIN-R40];
;;;; QEMU bpim2u defaults *(unverified)* [QEMU].

(in-package :sys.arm.allwin)

(defmodel bpim2u :family allwin :role :machine
  :doc "Banana Pi M2 Ultra (bpim2u): Allwinner R40 Cortex-A7x4, GIC-400, DW-APB UART, Timer, SD/MMC, GMAC"
  :features (:gic :sun8i)
  :ram-base #x40000000
  :ram-size #x80000000
  :sram-size #x0000C000
  :load-offset #x00008000
  :pic-base 0
  :gic-dist-base #x01C81000
  :gic-cpu-base #x01C82000
  :uart0-base #x01C28000
  :uart0-irq 1
  :timer-base #x01C20C00
  :timer-irq 22
  :ccu-base #x01C20000
  :sd-base #x01C0F000
  :sd-irq 32
  :emac-base #x01C50000
  :cpu-hz 1200000000)
