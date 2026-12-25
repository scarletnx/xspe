;;;; pegasos2.lisp - Genesi Pegasos II (Marvell MV64361 Discovery II + VIA VT8231) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Genesi Pegasos II ([CHRP]): Marvell MV64361 northbridge at 0xF1000000 +
;;;; VIA VT8231 southbridge, ISA I/O at 0xFE000000 (dual i8259, NS16550A, RTC, ATA),
;;;; PCI config at 0xF1000CF8/0xF1000CFC, boot ROM at 0xFFF00000.
;;;; QEMU pegasos2 addresses *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel pegasos2 :family ppcemb :role :machine
  :doc "Genesi Pegasos II: MV64361 + VIA VT8231, dual i8259, NS16550A, RTC, PCI, ATA, flash"
  :features (:pegasos2 :i8259 :isa-io :rtc :pci :ata :pflash)
  :pvr #x80010201
  :dram-mib 128
  :cpu-hz 1000000000
  :tb-hz 33333333
  :ccsr-base #xF1000000
  :uart-base 0
  :uart-stride 1
  :isa-io-base #xFE000000
  :pci-cfg-addr #xF1000CF8
  :pci-cfg-data #xF1000CFC
  :intc-base 0
  :flash-base #xFFF00000
  :flash-size #x00080000
  :reset-pc #xFFF00100)
