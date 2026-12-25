;;;; lm3s6965.lisp - TI Stellaris LM3S6965EVB (Cortex-M3) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Texas Instruments Stellaris LM3S6965 Datasheet [LM3S6965-DS];
;;;; QEMU lm3s6965evb defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel lm3s6965 :family cortexm :role :machine
  :doc "TI Stellaris LM3S6965EVB (lm3s6965evb): Cortex-M3, 256 KiB Flash, 64 KiB SRAM, PL011 UART"
  :features (:stellaris :pl011)
  :cpuid #x411FC231
  :flash-base #x00000000
  :flash-size #x00040000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00010000
  :ddr-base 0
  :ddr-size 0
  :uart-base #x4000C000
  :uart-irq 5
  :uart-kind 1
  :timer-base #x40030000
  :timer-irq 19
  :rcc-base #x400FE000
  :cpu-hz 12000000)
