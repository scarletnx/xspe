;;;; fby35.lisp - Meta Yosemite v3.5 BIC (ASPEED AST1030, Cortex-M4F) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ASPEED AST1030 MiniBMC Datasheet [ASPEED-1030];
;;;; QEMU fby35 defaults *(unverified)* [QEMU].

(in-package :sys.arm.aspeed)

(defmodel fby35 :family aspeed :role :machine
  :doc "Meta Yosemite v3.5 BIC (fby35): ASPEED AST1030 Cortex-M4F, 768 KiB SRAM, NVIC, 16550A UART"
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
