;;;; stm32vl.lisp - ST STM32VLDISCOVERY (STM32F100, Cortex-M3) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; STMicroelectronics STM32F100 Reference Manual [STM32F1-RM];
;;;; QEMU stm32vldiscovery defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel stm32vl :family cortexm :role :machine
  :doc "ST STM32VLDISCOVERY (stm32vldiscovery): STM32F100 Cortex-M3, 128 KiB Flash, 8 KiB SRAM, USART1"
  :features (:stm32 :stm32f1)
  :cpuid #x412FC231
  :flash-base #x08000000
  :flash-size #x00020000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00002000
  :ddr-base 0
  :ddr-size 0
  :uart-base #x40013800
  :uart-irq 37
  :uart-kind 2
  :timer-base #x40000000
  :timer-irq 28
  :rcc-base #x40021000
  :cpu-hz 24000000)
