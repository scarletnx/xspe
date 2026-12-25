;;;; ppce500.lisp - Freescale/NXP generic e500 PowerPC board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generic e500 platform ([MPC8544RM], [MPIC]): CCSR at 0xE0000000, MPIC at
;;;; +0x40000, NS16550A at +0x4500, PCIe config at +0x8000, CFI flash at 0xFC000000.
;;;; QEMU ppce500 CCSR/flash placement *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel ppce500 :family ppcemb :role :machine
  :doc "Freescale generic e500 (ppce500): CCSR, MPIC, NS16550A, PCIe, CFI flash"
  :features (:e500 :ccsr :mpic :uart-mmio :pci :pflash)
  :pvr #x80210030
  :dram-mib 128
  :cpu-hz 400000000
  :tb-hz 50000000
  :ccsr-base #xE0000000
  :uart-base #xE0004500
  :uart-stride 1
  :isa-io-base 0
  :pci-cfg-addr #xE0008000
  :pci-cfg-data #xE0008004
  :intc-base #xE0040000
  :flash-base #xFC000000
  :flash-size #x04000000
  :reset-pc #xFFFFFFFC)
