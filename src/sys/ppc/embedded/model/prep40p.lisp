;;;; prep40p.lisp - IBM RS/6000 7248 (40p) PowerPC Reference Platform (PReP) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM PReP 40p ([PREP]): ISA I/O space at 0x80000000 (dual i8259 PIC at 0x20/0xA0,
;;;; NS16550A COM1 at 0x3F8, MC146818 RTC at 0x70/0x71, ATA at 0x1F0/0x3F6), Raven
;;;; PCI config at 0x80000CF8/0x80000CFC, boot ROM/flash at 0xFFF00000.
;;;; QEMU 40p memory map *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel prep40p :family ppcemb :role :machine
  :doc "IBM RS/6000 7248 / 40p PReP: Raven PCI, ISA dual i8259, NS16550A, RTC, ATA, flash"
  :features (:prep :i8259 :isa-io :rtc :pci :ata :pflash)
  :pvr #x00040103
  :dram-mib 128
  :cpu-hz 133000000
  :tb-hz 16666666
  :ccsr-base 0
  :uart-base 0
  :uart-stride 1
  :isa-io-base #x80000000
  :pci-cfg-addr #x80000CF8
  :pci-cfg-data #x80000CFC
  :intc-base 0
  :flash-base #xFFF00000
  :flash-size #x00100000
  :reset-pc #xFFF00100)
