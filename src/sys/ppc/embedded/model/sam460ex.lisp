;;;; sam460ex.lisp - ACube Systems Sam460ex (AMCC PowerPC 460EX) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ACube Sam460ex ([PPC440UM]): PPC460EX UIC, NS16550A UART at 0xEF600300,
;;;; PCIe config at 0xEEC00000, SATA/ATA, NOR flash at 0xFFF00000.
;;;; QEMU sam460ex physical map *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel sam460ex :family ppcemb :role :machine
  :doc "ACube Sam460ex (PPC460EX): UIC, NS16550A, PCI, ATA, CFI flash"
  :features (:ppc460 :uic :uart-mmio :pci :ata :pflash)
  :pvr #x130218A4
  :dram-mib 128
  :cpu-hz 1150000000
  :tb-hz 1150000000
  :ccsr-base 0
  :uart-base #xEF600300
  :uart-stride 1
  :isa-io-base 0
  :pci-cfg-addr #xEEC00000
  :pci-cfg-data #xEEC00004
  :intc-base #xEF600000
  :flash-base #xFFF00000
  :flash-size #x00100000
  :reset-pc #xFFFFFFFC)
