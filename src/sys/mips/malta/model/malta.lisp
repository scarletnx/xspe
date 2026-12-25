;;;; malta.lisp - MIPS Malta development board model (GT-64120 + PIIX4).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MIPS Malta ([MALTA-UM], [GT64120]): GT-64120 system controller at 0x1BE00000,
;;;; FPGA/CBUS registers at 0x1F000000 (CBUS UART 0x1F000900, 8-byte stride),
;;;; PIIX4 ISA I/O at 0x18000000 (dual i8259, i8254, MC146818 RTC, NS16550A, ATA),
;;;; PCI VGA, 4 MiB flash at 0x1FC00000. QEMU malta addresses *(unverified)* [QEMU].

(in-package :sys.malta)

(defmodel malta :family mipsbrd :role :machine
  :doc "MIPS Malta: GT-64120 + PIIX4 + dual i8259 + i8254 + RTC + NS16550A + PCI + ATA + VGA"
  :features (:malta :gt64120 :piix4 :i8259 :i8254 :rtc :isa-io :pci :ata :vga :pflash)
  :dram-mib 128
  :cpu-hz 200000000
  :isa-io-base #x18000000
  :uart-mmio-base #x1F000900
  :uart-stride 8
  :north-base #x1BE00000
  :fpga-base #x1F000000
  :flash-base #x1FC00000
  :flash-size #x00400000
  :reset-pc #xBFC00000)
