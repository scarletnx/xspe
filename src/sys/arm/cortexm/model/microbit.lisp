;;;; microbit.lisp - BBC micro:bit (Nordic nRF51822, Cortex-M0) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Nordic Semiconductor nRF51 Series Reference Manual [NRF51-RM];
;;;; QEMU microbit defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel microbit :family cortexm :role :machine
  :doc "BBC micro:bit (microbit): Nordic nRF51822 Cortex-M0, 256 KiB Flash, 16 KiB SRAM, nRF51 UART"
  :features (:nrf51)
  :cpuid #x410CC200
  :flash-base #x00000000
  :flash-size #x00040000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00004000
  :ddr-base 0
  :ddr-size 0
  :uart-base #x40002000
  :uart-irq 2
  :uart-kind 4
  :timer-base #x40008000
  :timer-irq 8
  :rcc-base #x40000000
  :cpu-hz 16000000)
