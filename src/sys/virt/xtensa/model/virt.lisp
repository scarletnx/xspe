;;;; virt.lisp - QEMU Xtensa Virt machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows QEMU's hw/xtensa/virt.c *(unverified)* [QEMU].

(in-package :sys.virt.xtensa)

(defmodel virt :family virt_xtensa :role :machine
  :doc "Xtensa Virt (PCIe ECAM, VirtIO-MMIO, NS16550A UART, SIMCALL)"
  :features (:uart :pcie :virtio-mmio :semihost)
  :ram-base #x00000000
  :ram-default-mib 128
  :uart-base #xFD050020
  :uart-irq 0
  :fpga-base 0
  :pflash-base 0
  :pflash-size 0
  :virtio-base #xFD080000
  :virtio-stride #x200
  :virtio-count 4
  :ecam-base #xD0000000
  :ecam-size #x10000000)
