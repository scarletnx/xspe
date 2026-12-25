;;;; rx62n7.lisp - Renesas RX62N R5F562N7 (gdbsim-r5f562n7) MCU board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [RX62NHW] (R5F562N7: 64 KiB SRAM #x00000000, 32 KiB
;;;; Data Flash #x00100000, 384 KiB ROM #xFFFA0000..#xFFFFFFFF, 96 MHz ICLK /
;;;; 48 MHz PCLK). QEMU gdbsim-r5f562n7 SDRAM layout *(unverified)* ([QEMU]).

(in-package :sys.rxgdb)

(defmodel rx62n7 :family rxgdb :role :machine
  :doc "Renesas RX62N R5F562N7 (gdbsim-r5f562n7): 64 KiB SRAM, 384 KiB ROM, ICU, SCI0, CMT0/1, TPU"
  :features (:rx62n :r5f562n7)
  :clock-hz 96000000
  :sram-size #x00010000
  :rom-base #xFFFA0000
  :rom-size #x00060000
  :sdram-base #x08000000
  :sdram-size #x01000000)
