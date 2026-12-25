;;;; vexpa15.lisp - ARM Versatile Express CoreTile Express A15x2 (vexpress-a15) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Versatile Express Cortex-A Series memory map [ARM-DUI0447J];
;;;; GIC SPI assignments and QEMU defaults *(unverified)* [QEMU].

(in-package :sys.arm.vexpress)

(defmodel vexpa15 :family vexpress :role :machine
  :doc "ARM Versatile Express A15 (vexpress-a15): Cortex-A15, GIC, PL011, SP804, PL031, PL111/HDLCD, pflash, MMCI"
  :features (:vexpress :pl111 :hdlcd :pflash :mmci)
  :ram-base #x80000000
  :ram-size #x40000000
  :load-offset #x00010000
  :pflash-base #x08000000
  :pflash-size #x04000000
  :sysregs-base #x1C010000
  :sys-id #x14000237
  :gic-dist-base #x2C001000
  :gic-cpu-base #x2C002000
  :uart0-base #x1C090000
  :uart1-base #x1C0A0000
  :uart0-spi 5
  :sp804-0-base #x1C110000
  :sp804-1-base #x1C120000
  :sp804-0-spi 2
  :sp804-1-spi 3
  :pl031-base #x1C170000
  :pl031-spi 4
  :clcd-base #x1C1F0000
  :clcd-spi 14
  :sd-base #x1C050000
  :sd-spi 9
  :cpu-hz 24000000)
