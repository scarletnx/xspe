;;;; fuloong.lisp - Lemote Fuloong 2E (Loongson 2E + Bonito64 + VIA VT82C686B) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lemote Fuloong 2E ([BONITO64]): Bonito64 northbridge at 0x1FE00000, VIA
;;;; VT82C686B ISA I/O at 0x1FD00000 (dual i8259, i8254, RTC, NS16550A, ATA),
;;;; PCI, VGA, PMON flash at 0x1FC00000. QEMU fuloong2e map *(unverified)* [QEMU].

(in-package :sys.malta)

(defmodel fuloong :family mipsbrd :role :machine
  :doc "Lemote Fuloong 2E (fuloong2e): Bonito64 + VT82C686B + i8259 + i8254 + RTC + UART + PCI + ATA + VGA"
  :features (:fuloong :bonito64 :i8259 :i8254 :rtc :isa-io :pci :ata :vga :pflash)
  :dram-mib 128
  :cpu-hz 666000000
  :isa-io-base #x1FD00000
  :uart-mmio-base 0
  :uart-stride 1
  :north-base #x1FE00000
  :fpga-base 0
  :flash-base #x1FC00000
  :flash-size #x00080000
  :reset-pc #xBFC00000)
