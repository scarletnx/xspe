;;;; vexpa9.lisp - ARM Versatile Express CoreTile Express A9x4 (vexpress-a9) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Versatile Express Motherboard V2M-P1 legacy memory map [ARM-DUI0447J];
;;;; GIC SPI assignments and QEMU defaults *(unverified)* [QEMU].

(in-package :sys.arm.vexpress)

(defmodel vexpa9 :family vexpress :role :machine
  :doc "ARM Versatile Express A9 (vexpress-a9): Cortex-A9, GIC, PL011, SP804, PL031, PL111, pflash, MMCI"
  :features (:vexpress :pl111 :pflash :mmci)
  :ram-base #x60000000
  :ram-size #x40000000
  :load-offset #x00010000
  :pflash-base #x40000000
  :pflash-size #x04000000
  :sysregs-base #x10000000
  :sys-id #x1190F500
  :gic-dist-base #x1E001000
  :gic-cpu-base #x1E000100
  :uart0-base #x10009000
  :uart1-base #x1000A000
  :uart0-spi 5
  :sp804-0-base #x10011000
  :sp804-1-base #x10012000
  :sp804-0-spi 2
  :sp804-1-spi 3
  :pl031-base #x10017000
  :pl031-spi 4
  :clcd-base #x10020000
  :clcd-spi 14
  :sd-base #x10005000
  :sd-spi 9
  :cpu-hz 24000000)
