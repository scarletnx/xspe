;;;; netduin2.lisp - Netduino 2 (STM32F205, Cortex-M3) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; STMicroelectronics STM32F205 Reference Manual [STM32F2-RM];
;;;; QEMU netduino2 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel netduin2 :family cortexm :role :machine
  :doc "Netduino 2 (netduino2): STM32F205 Cortex-M3, 1 MiB Flash, 128 KiB SRAM, STM32 USART1"
  :features (:stm32 :stm32f2)
  :cpuid #x412FC231
  :flash-base #x08000000
  :flash-size #x00100000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00020000
  :ddr-base 0
  :ddr-size 0
  :uart-base #x40011000
  :uart-irq 37
  :uart-kind 2
  :timer-base #x40000000
  :timer-irq 28
  :rcc-base #x40023800
  :cpu-hz 120000000)
