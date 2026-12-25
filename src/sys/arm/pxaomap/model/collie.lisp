;;;; collie.lisp - Sharp Zaurus SL-5500 Collie (Intel StrongARM SA-1110) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel StrongARM SA-1110 Microprocessor Developer's Manual [SA1110-DM];
;;;; QEMU collie defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel collie :family pxaomap :role :machine
  :doc "Sharp Zaurus SL-5500 (collie): Intel StrongARM SA-1110, 64 MiB SDRAM, SA1110 IC/UART/OSTimer"
  :features (:sa1110)
  :ram-base #xC0000000
  :ram-size #x04000000
  :flash-base #x00000000
  :flash-size #x01000000
  :load-offset #x00008000
  :ic-base #x90050000
  :uart-base #x80050000
  :uart-irq 17
  :uart-kind 1
  :timer-base #x90000000
  :timer-irq 26
  :gpio-base #x90040000
  :cpu-hz 206400000)
