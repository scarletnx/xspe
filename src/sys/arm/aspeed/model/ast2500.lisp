;;;; ast2500.lisp - ASPEED AST2500-EVB (ARM1176JZF-S) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ASPEED AST2500 BMC SoC Datasheet [ASPEED-2500];
;;;; QEMU ast2500-evb defaults *(unverified)* [QEMU].

(in-package :sys.arm.aspeed)

(defmodel ast2500 :family aspeed :role :machine
  :doc "ASPEED AST2500 EVB (ast2500-evb): ARM1176JZF-S, VIC, 16550A UART, SCU, Timer, I2C, SPI"
  :features (:aspeed-vic :ast2500)
  :ram-base #x80000000
  :ram-size #x20000000
  :flash-base #x20000000
  :flash-size #x02000000
  :load-offset #x00008000
  :vic-base #x1E6C0000
  :gic-dist-base 0
  :gic-cpu-base 0
  :uart-base #x1E784000
  :uart-irq 10
  :scu-base #x1E6E2000
  :silicon-rev #x04010303
  :timer-base #x1E782000
  :timer-irq 16
  :i2c-base #x1E78A000
  :fmc-base #x1E620000
  :cpu-hz 792000000)
