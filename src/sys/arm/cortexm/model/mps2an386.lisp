;;;; mps2an386.lisp - ARM MPS2 AN386 (Cortex-M4 FPGA image) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Application Note AN386 Cortex-M4 SMM on V2M-MPS2 [ARM-AN386];
;;;; QEMU mps2-an386 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel mps2an386 :family cortexm :role :machine
  :doc "ARM MPS2 AN386 (mps2-an386): Cortex-M4, 4 MiB ZBT SSRAM, 4 MiB SRAM, CMSDK UART0"
  :features (:mps2 :cmsdk)
  :cpuid #x410FC241
  :flash-base #x00000000
  :flash-size #x00400000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00400000
  :ddr-base #x21000000
  :ddr-size #x01000000
  :uart-base #x40004000
  :uart-irq 0
  :uart-kind 0
  :timer-base #x40002000
  :timer-irq 10
  :rcc-base #x40028000
  :cpu-hz 25000000)
