;;;; rainier.lisp - IBM Rainier BMC (ASPEED AST2600, Cortex-A7x2) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ASPEED AST2600 BMC SoC Datasheet [ASPEED-2600];
;;;; QEMU rainier-bmc defaults *(unverified)* [QEMU].

(in-package :sys.arm.aspeed)

(defmodel rainier :family aspeed :role :machine
  :doc "IBM Rainier BMC (rainier-bmc): ASPEED AST2600 Cortex-A7x2, GIC, 16550A UART, SCU, I2C, SPI"
  :features (:gic :ast2600)
  :ram-base #x80000000
  :ram-size #x40000000
  :flash-base #x20000000
  :flash-size #x04000000
  :load-offset #x00008000
  :vic-base 0
  :gic-dist-base #x40461000
  :gic-cpu-base #x40462000
  :uart-base #x1E784000
  :uart-irq 8
  :scu-base #x1E6E2000
  :silicon-rev #x05030303
  :timer-base #x1E782000
  :timer-irq 16
  :i2c-base #x1E78A000
  :fmc-base #x1E620000
  :cpu-hz 1200000000)
