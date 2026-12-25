;;;; ml507.lisp - Xilinx Virtex-5 ML507 (PPC440) evaluation board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Xilinx Virtex-5 ML507 ([PPC440UM]): XPS INTC at 0x81800000, XPS Timer at
;;;; 0x83C00000, NS16550A at 0x83E01003 (4-byte stride), CFI flash at 0xFC000000.
;;;; QEMU virtex-ml507 addresses *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel ml507 :family ppcemb :role :machine
  :doc "Xilinx Virtex-5 ML507 (virtex-ml507): PPC440, XPS INTC, XPS Timer, NS16550A, CFI flash"
  :features (:ppc440 :xps-intc :uart-mmio :pflash)
  :pvr #x7FF21912
  :dram-mib 128
  :cpu-hz 400000000
  :tb-hz 400000000
  :ccsr-base 0
  :uart-base #x83E01003
  :uart-stride 4
  :isa-io-base 0
  :pci-cfg-addr 0
  :pci-cfg-data 0
  :intc-base #x81800000
  :flash-base #xFC000000
  :flash-size #x02000000
  :reset-pc #xFFFFFFFC)
