;;;; mps3an547.lisp - ARM MPS3 AN547 (Cortex-M55 Corstone-300) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Application Note AN547 Corstone-300 on V2M-MPS3 [ARM-AN547];
;;;; QEMU mps3-an547 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel mps3an547 :family cortexm :role :machine
  :doc "ARM MPS3 AN547 (mps3-an547): Cortex-M55 Corstone-300, ITCM/SRAM/DDR, CMSDK UART0"
  :features (:mps3 :cmsdk :tz-m)
  :cpuid #x410FD221
  :flash-base #x10000000
  :flash-size #x00080000
  :flash-alias #x00000000
  :sram-base #x20000000
  :sram-size #x00080000
  :ddr-base #x60000000
  :ddr-size #x02000000
  :uart-base #x49303000
  :uart-irq 32
  :uart-kind 0
  :timer-base #x48002000
  :timer-irq 5
  :rcc-base #x49302000
  :cpu-hz 32000000)
