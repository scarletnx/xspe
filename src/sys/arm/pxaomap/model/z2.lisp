;;;; z2.lisp - Zipit Z2 Wireless Messenger (PXA270) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel PXA27x Processor Family Developer's Manual [PXA270-DM];
;;;; QEMU z2 defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel z2 :family pxaomap :role :machine
  :doc "Zipit Z2 (z2): PXA270 XScale, 32 MiB SDRAM, 8 MiB Flash, FFUART, PXA IC/OSTimer"
  :features (:pxa :pxa270)
  :ram-base #xA0000000
  :ram-size #x02000000
  :flash-base #x00000000
  :flash-size #x00800000
  :load-offset #x00008000
  :ic-base #x40D00000
  :uart-base #x40100000
  :uart-irq 22
  :uart-kind 0
  :timer-base #x40A00000
  :timer-irq 26
  :gpio-base #x40E00000
  :cpu-hz 312000000)
