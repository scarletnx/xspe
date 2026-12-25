;;;; bl475e.lisp - ST B-L475E-IOT01A (STM32L475, Cortex-M4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; STMicroelectronics STM32L475 Reference Manual [STM32L4-RM];
;;;; QEMU b-l475e-iot01a defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel bl475e :family cortexm :role :machine
  :doc "ST B-L475E-IOT01A (b-l475e-iot01a): STM32L475 Cortex-M4, 1 MiB Flash, 96 KiB SRAM, L4 USART1"
  :features (:stm32 :stm32l4)
  :cpuid #x410FC241
  :flash-base #x08000000
  :flash-size #x00100000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00018000
  :ddr-base 0
  :ddr-size 0
  :uart-base #x40013800
  :uart-irq 37
  :uart-kind 3
  :timer-base #x40000000
  :timer-irq 28
  :rcc-base #x40021000
  :cpu-hz 80000000)
