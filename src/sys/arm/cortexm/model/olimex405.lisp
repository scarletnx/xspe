;;;; olimex405.lisp - Olimex STM32-H405 (STM32F405, Cortex-M4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; STMicroelectronics STM32F405 Reference Manual [STM32F4-RM];
;;;; QEMU olimex-stm32-h405 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel olimex405 :family cortexm :role :machine
  :doc "Olimex STM32-H405 (olimex-stm32-h405): STM32F405 Cortex-M4, 1 MiB Flash, 128 KiB SRAM, USART1"
  :features (:stm32 :stm32f4)
  :cpuid #x410FC241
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
  :cpu-hz 168000000)
