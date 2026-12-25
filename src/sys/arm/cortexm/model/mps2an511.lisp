;;;; mps2an511.lisp - ARM MPS2+ AN511 (DesignStart Cortex-M3 FPGA image) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Application Note AN511 Cortex-M3 DesignStart on V2M-MPS2+ [ARM-AN511];
;;;; QEMU mps2-an511 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel mps2an511 :family cortexm :role :machine
  :doc "ARM MPS2+ AN511 (mps2-an511): Cortex-M3 DesignStart, 4 MiB SSRAM, 4 MiB SRAM, CMSDK UART0"
  :features (:mps2 :cmsdk)
  :cpuid #x412FC231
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
