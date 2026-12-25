;;;; lm3s811.lisp - TI Stellaris LM3S811EVB (Cortex-M3) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Texas Instruments Stellaris LM3S811 Datasheet [LM3S811-DS];
;;;; QEMU lm3s811evb defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel lm3s811 :family cortexm :role :machine
  :doc "TI Stellaris LM3S811EVB (lm3s811evb): Cortex-M3, 64 KiB Flash, 8 KiB SRAM, PL011 UART"
  :features (:stellaris :pl011)
  :cpuid #x411FC231
  :flash-base #x00000000
  :flash-size #x00010000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00002000
  :ddr-base 0
  :ddr-size 0
  :uart-base #x4000C000
  :uart-irq 5
  :uart-kind 1
  :timer-base #x40030000
  :timer-irq 19
  :rcc-base #x400FE000
  :cpu-hz 12000000)
