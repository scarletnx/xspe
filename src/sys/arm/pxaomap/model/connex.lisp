;;;; connex.lisp - Gumstix Connex (PXA255) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel PXA255 Processor Developer's Manual [PXA255-DM];
;;;; QEMU connex defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel connex :family pxaomap :role :machine
  :doc "Gumstix Connex (connex): PXA255 XScale, 64 MiB SDRAM, 16 MiB Flash, FFUART"
  :features (:pxa :pxa255)
  :ram-base #xA0000000
  :ram-size #x04000000
  :flash-base #x00000000
  :flash-size #x01000000
  :load-offset #x00008000
  :ic-base #x40D00000
  :uart-base #x40100000
  :uart-irq 22
  :uart-kind 0
  :timer-base #x40A00000
  :timer-irq 26
  :gpio-base #x40E00000
  :cpu-hz 400000000)
