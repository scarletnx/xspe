;;;; mpc8544.lisp - Freescale MPC8544DS development system model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Freescale MPC8544DS ([MPC8544RM]): CCSR at 0xE0000000, MPIC at +0x40000,
;;;; DUART NS16550A at +0x4500/+0x4600, PCIe at +0x8000, flash at 0xFE000000.
;;;; QEMU mpc8544ds map *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel mpc8544 :family ppcemb :role :machine
  :doc "Freescale MPC8544DS (mpc8544ds): CCSR, MPIC, dual NS16550A, PCIe, CFI flash"
  :features (:e500 :mpc8544 :ccsr :mpic :uart-mmio :pci :pflash)
  :pvr #x80210022
  :dram-mib 128
  :cpu-hz 800000000
  :tb-hz 50000000
  :ccsr-base #xE0000000
  :uart-base #xE0004500
  :uart-stride 1
  :isa-io-base 0
  :pci-cfg-addr #xE0008000
  :pci-cfg-data #xE0008004
  :intc-base #xE0040000
  :flash-base #xFE000000
  :flash-size #x02000000
  :reset-pc #xFFFFFFFC)
