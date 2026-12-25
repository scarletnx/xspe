;;;; dev88.lisp - Axis DevBoard 88 (ETRAX FS, axis-dev88) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [ETRAXFS] (CRISv32 at 200 MHz, 128 KiB internal SRAM
;;;; at #x38000000, DDR SDRAM at #x40000000, ETRAX FS peripheral registers at
;;;; #xB0000000..#xB004FFFF). QEMU axis-dev88 board layout and IRQ numbers
;;;; *(unverified)* ([QEMU]).

(in-package :sys.axisb)

(defmodel dev88 :family axisb :role :machine
  :doc "Axis DevBoard 88 (axis-dev88): ETRAX FS CRISv32, 64 MiB DDR, 128 KiB SRAM, PIC/Timer/SER0/NAND/Eth"
  :features (:etraxfs :dev88 :ser0 :timer :nand :eth)
  :clock-hz 200000000
  :ram-addr #x40000000
  :ram-size #x04000000
  :sram-addr #x38000000
  :sram-size #x00020000
  :flash-size #x00800000
  :ser0-irq 20
  :timer-irq 27
  :eth-irq 25
  :default-entry #x40000000)
