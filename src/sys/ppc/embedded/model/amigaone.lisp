;;;; amigaone.lisp - Eyetech AmigaOne (Articia S + VIA VT82C686B) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Eyetech AmigaOne ([CHRP]): Articia S northbridge + VIA VT82C686B southbridge,
;;;; ISA I/O at 0xFE000000 (dual i8259, NS16550A COM1 0x3F8, MC146818 RTC, ATA),
;;;; PCI config at 0xFEC00CF8/0xFEE00CFC, boot ROM at 0xFFF00000.
;;;; QEMU amigaone addresses *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel amigaone :family ppcemb :role :machine
  :doc "Eyetech AmigaOne: Articia S + VIA VT82C686B, dual i8259, NS16550A, RTC, PCI, ATA, flash"
  :features (:amigaone :i8259 :isa-io :rtc :pci :ata :pflash)
  :pvr #x000C0209
  :dram-mib 128
  :cpu-hz 800000000
  :tb-hz 33333333
  :ccsr-base 0
  :uart-base 0
  :uart-stride 1
  :isa-io-base #xFE000000
  :pci-cfg-addr #xFEC00CF8
  :pci-cfg-data #xFEE00CFC
  :intc-base 0
  :flash-base #xFFF00000
  :flash-size #x00080000
  :reset-pc #xFFF00100)
