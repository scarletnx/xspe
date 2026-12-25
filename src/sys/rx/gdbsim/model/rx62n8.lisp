;;;; rx62n8.lisp - Renesas RX62N R5F562N8 (gdbsim-r5f562n8) MCU board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [RX62NHW] (R5F562N8: 96 KiB SRAM #x00000000, 32 KiB
;;;; Data Flash #x00100000, 512 KiB ROM #xFFF80000..#xFFFFFFFF, 96 MHz ICLK /
;;;; 48 MHz PCLK). QEMU gdbsim-r5f562n8 SDRAM layout *(unverified)* ([QEMU]).

(in-package :sys.rxgdb)

(defmodel rx62n8 :family rxgdb :role :machine
  :doc "Renesas RX62N R5F562N8 (gdbsim-r5f562n8): 96 KiB SRAM, 512 KiB ROM, ICU, SCI0, CMT0/1, TPU"
  :features (:rx62n :r5f562n8)
  :clock-hz 96000000
  :sram-size #x00018000
  :rom-base #xFFF80000
  :rom-size #x00080000
  :sdram-base #x08000000
  :sdram-size #x01000000)
