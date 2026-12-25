;;;; cubie.lisp - Cubieboard (Allwinner A10 sun4i, Cortex-A8) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Allwinner A10 User Manual [ALLWIN-A10];
;;;; QEMU cubieboard defaults *(unverified)* [QEMU].

(in-package :sys.arm.allwin)

(defmodel cubie :family allwin :role :machine
  :doc "Cubieboard (cubieboard): Allwinner A10 Cortex-A8, A10-PIC, DW-APB UART, Timer, SD/MMC, EMAC"
  :features (:a10-pic :sun4i)
  :ram-base #x40000000
  :ram-size #x20000000
  :sram-size #x0000C000
  :load-offset #x00008000
  :pic-base #x01C20400
  :gic-dist-base 0
  :gic-cpu-base 0
  :uart0-base #x01C28000
  :uart0-irq 1
  :timer-base #x01C20C00
  :timer-irq 22
  :ccu-base #x01C20000
  :sd-base #x01C0F000
  :sd-irq 32
  :emac-base #x01C0B000
  :cpu-hz 1008000000)
