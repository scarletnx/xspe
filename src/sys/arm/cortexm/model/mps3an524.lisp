;;;; mps3an524.lisp - ARM MPS3 AN524 (Dual Cortex-M33 SSE-200) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Application Note AN524 SSE-200 on V2M-MPS3 [ARM-AN524];
;;;; QEMU mps3-an524 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel mps3an524 :family cortexm :role :machine
  :doc "ARM MPS3 AN524 (mps3-an524): Dual Cortex-M33, 8 MiB QSPI/BRAM, 32 MiB DDR, CMSDK UART0"
  :features (:mps3 :cmsdk :tz-m)
  :cpuid #x410FD214
  :flash-base #x10000000
  :flash-size #x00800000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00080000
  :ddr-base #x60000000
  :ddr-size #x02000000
  :uart-base #x41303000
  :uart-irq 32
  :uart-kind 0
  :timer-base #x40002000
  :timer-irq 5
  :rcc-base #x41302000
  :cpu-hz 32000000)
