;;;; palmetto.lisp - OpenPower Palmetto BMC (ASPEED AST2400, ARM926EJ-S) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ASPEED AST2400 BMC SoC Datasheet [ASPEED-2400];
;;;; QEMU palmetto-bmc defaults *(unverified)* [QEMU].

(in-package :sys.arm.aspeed)

(defmodel palmetto :family aspeed :role :machine
  :doc "Palmetto BMC (palmetto-bmc): ASPEED AST2400 ARM926EJ-S, VIC, 16550A UART, SCU, Timer, I2C, SPI"
  :features (:aspeed-vic :ast2400)
  :ram-base #x40000000
  :ram-size #x10000000
  :flash-base #x20000000
  :flash-size #x02000000
  :load-offset #x00008000
  :vic-base #x1E6C0000
  :gic-dist-base 0
  :gic-cpu-base 0
  :uart-base #x1E784000
  :uart-irq 10
  :scu-base #x1E6E2000
  :silicon-rev #x02010303
  :timer-base #x1E782000
  :timer-irq 16
  :i2c-base #x1E78A000
  :fmc-base #x1E620000
  :cpu-hz 384000000)
