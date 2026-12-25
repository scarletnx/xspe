;;;; mps2an505.lisp - ARM MPS2+ AN505 (Cortex-M33 IoTKit FPGA image) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Application Note AN505 Cortex-M33 IoTKit on V2M-MPS2+ [ARM-AN505];
;;;; QEMU mps2-an505 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel mps2an505 :family cortexm :role :machine
  :doc "ARM MPS2+ AN505 (mps2-an505): Cortex-M33, 4 MiB SSRAM1, 4 MiB SRAM, CMSDK UART0"
  :features (:mps2 :cmsdk :tz-m)
  :cpuid #x410FD214
  :flash-base #x10000000
  :flash-size #x00400000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00400000
  :ddr-base #x28000000
  :ddr-size #x00400000
  :uart-base #x40200000
  :uart-irq 32
  :uart-kind 0
  :timer-base #x40002000
  :timer-irq 5
  :rcc-base #x40202000
  :cpu-hz 20000000)
