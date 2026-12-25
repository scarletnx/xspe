;;;; mps2an500.lisp - ARM MPS2 AN500 (Cortex-M7 FPGA image) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Application Note AN500 Cortex-M7 SMM on V2M-MPS2 [ARM-AN500];
;;;; QEMU mps2-an500 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel mps2an500 :family cortexm :role :machine
  :doc "ARM MPS2 AN500 (mps2-an500): Cortex-M7, 4 MiB SSRAM, 4 MiB SRAM, 16 MiB PSRAM, CMSDK UART0"
  :features (:mps2 :cmsdk)
  :cpuid #x411FC270
  :flash-base #x00000000
  :flash-size #x00400000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00400000
  :ddr-base #x60000000
  :ddr-size #x01000000
  :uart-base #x40004000
  :uart-irq 0
  :uart-kind 0
  :timer-base #x40002000
  :timer-irq 10
  :rcc-base #x40028000
  :cpu-hz 25000000)
