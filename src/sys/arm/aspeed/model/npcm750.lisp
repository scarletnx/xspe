;;;; npcm750.lisp - Nuvoton Poleg NPCM750-EVB (Cortex-A9x2 BMC) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Nuvoton NPCM7xx Poleg BMC Datasheet [NPCM7XX-DS];
;;;; QEMU npcm750-evb defaults *(unverified)* [QEMU].

(in-package :sys.arm.aspeed)

(defmodel npcm750 :family aspeed :role :machine
  :doc "Nuvoton Poleg NPCM750 EVB (npcm750-evb): Cortex-A9x2, GIC, 16550A UART, GCR, Timer, I2C, FIU"
  :features (:gic :npcm)
  :ram-base #x00000000
  :ram-size #x20000000
  :flash-base #x80000000
  :flash-size #x02000000
  :load-offset #x00008000
  :vic-base 0
  :gic-dist-base #xF03FE000
  :gic-cpu-base #xF03FC100
  :uart-base #xF0001000
  :uart-irq 2
  :scu-base #xF0800000
  :silicon-rev #x04A92750
  :timer-base #xF0008000
  :timer-irq 32
  :i2c-base #xF0080000
  :fmc-base #xFB000000
  :cpu-hz 800000000)
