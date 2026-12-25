;;;; mps2an521.lisp - ARM MPS2+ AN521 (Dual Cortex-M33 SSE-200) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Application Note AN521 SSE-200 on V2M-MPS2+ [ARM-AN521];
;;;; QEMU mps2-an521 defaults *(unverified)* [QEMU].

(in-package :sys.arm.cortexm)

(defmodel mps2an521 :family cortexm :role :machine
  :doc "ARM MPS2+ AN521 (mps2-an521): Dual Cortex-M33 SSE-200, 4 MiB SSRAM, 4 MiB SRAM, CMSDK UART0"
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
