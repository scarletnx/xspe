;;;; musicpal.lisp - Freecom MusicPal (Marvell MV88W8618, ARM926EJ-S) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Marvell MV88W8618 peripheral map and QEMU musicpal defaults *(unverified)* [QEMU].

(in-package :sys.arm.pxaomap)

(defmodel musicpal :family pxaomap :role :machine
  :doc "Freecom MusicPal (musicpal): Marvell MV88W8618 ARM926EJ-S, 32 MiB RAM, PIC, 16550A UART"
  :features (:mv88w)
  :ram-base #x00000000
  :ram-size #x02000000
  :flash-base #xFF800000
  :flash-size #x00800000
  :load-offset #x00008000
  :ic-base #x90000000
  :uart-base #x8000C840
  :uart-irq 12
  :uart-kind 0
  :timer-base #x8000B000
  :timer-irq 8
  :gpio-base #x8000D000
  :cpu-hz 125000000)
