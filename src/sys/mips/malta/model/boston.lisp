;;;; boston.lisp - Imagination MIPS Boston FPGA board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imagination MIPS Boston: CM/GIC/CPC at 0x16100000, platform registers at
;;;; 0x17FFD000, NS16550A UART at 0x17FFE000 (4-byte stride), PCIe, flash at
;;;; 0x18000000 / 0x1FC00000. QEMU boston map *(unverified)* from [QEMU].

(in-package :sys.malta)

(defmodel boston :family mipsbrd :role :machine
  :doc "MIPS Boston: CM/GIC/CPC + platform regs + NS16550A + PCIe + flash"
  :features (:boston :pci :pflash)
  :dram-mib 128
  :cpu-hz 500000000
  :isa-io-base 0
  :uart-mmio-base #x17FFE000
  :uart-stride 4
  :north-base #x16100000
  :fpga-base #x17FFD000
  :flash-base #x1FC00000
  :flash-size #x00400000
  :reset-pc #xBFC00000)
