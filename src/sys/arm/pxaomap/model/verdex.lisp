;;;; verdex.lisp - Gumstix Verdex (PXA270) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel PXA27x Processor Family Developer's Manual [PXA270-DM];
;;;; QEMU verdex defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel verdex :family pxaomap :role :machine
  :doc "Gumstix Verdex (verdex): PXA270 XScale, 256 MiB SDRAM, 32 MiB Flash, FFUART"
  :features (:pxa :pxa270)
  :ram-base #xA0000000
  :ram-size #x10000000
  :flash-base #x00000000
  :flash-size #x02000000
  :load-offset #x00008000
  :ic-base #x40D00000
  :uart-base #x40100000
  :uart-irq 22
  :uart-kind 0
  :timer-base #x40A00000
  :timer-irq 26
  :gpio-base #x40E00000
  :cpu-hz 400000000)
