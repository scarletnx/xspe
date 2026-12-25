;;;; highbank.lisp - Calxeda ECX-1000 Highbank (highbank) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Calxeda ECX-1000 Cortex-A9x4 server SoC [CALXEDA-HB];
;;;; peripheral addresses and SPI assignments *(unverified)* [QEMU].

(in-package :sys.arm.vexpress)

(defmodel highbank :family vexpress :role :machine
  :doc "Calxeda Highbank (ECX-1000): Cortex-A9x4, GIC, PL011, SP804, PL031, SDHCI, sregs"
  :features (:calxeda :sdhci)
  :ram-base #x00000000
  :ram-size #x40000000
  :load-offset #x00010000
  :pflash-base 0
  :pflash-size 0
  :sysregs-base #xFFF3C000
  :sys-id #x00000001
  :gic-dist-base #xFFF11000
  :gic-cpu-base #xFFF10100
  :uart0-base #xFFF36000
  :uart1-base 0
  :uart0-spi 20
  :sp804-0-base #xFFF34000
  :sp804-1-base 0
  :sp804-0-spi 18
  :sp804-1-spi 0
  :pl031-base #xFFF35000
  :pl031-spi 19
  :clcd-base 0
  :clcd-spi 0
  :sd-base #xFFE0E000
  :sd-spi 84
  :cpu-hz 150000000)
