;;;; ast1030.lisp - ASPEED AST1030-EVB (Cortex-M4F MiniBMC) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ASPEED AST1030 MiniBMC Datasheet [ASPEED-1030];
;;;; QEMU ast1030-evb defaults *(unverified)* [QEMU].

(in-package :sys.arm.aspeed)

(defmodel ast1030 :family aspeed :role :machine
  :doc "ASPEED AST1030 EVB (ast1030-evb): Cortex-M4F, 768 KiB SRAM, NVIC, 16550A UART, SCU"
  :features (:nvic :cortex-m :ast1030)
  :ram-base #x00000000
  :ram-size #x000C0000
  :flash-base #x80000000
  :flash-size #x00100000
  :load-offset #x00000000
  :vic-base 0
  :gic-dist-base 0
  :gic-cpu-base 0
  :uart-base #x7E784000
  :uart-irq 8
  :scu-base #x7E6E2000
  :silicon-rev #x08000003
  :timer-base #x7E782000
  :timer-irq 16
  :i2c-base #x7E78A000
  :fmc-base #x7E620000
  :cpu-hz 200000000)
