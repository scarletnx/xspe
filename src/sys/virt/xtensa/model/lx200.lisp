;;;; lx200.lisp - Tensilica XT-AV200 / LX200 FPGA board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows QEMU's hw/xtensa/xtfpga.c *(unverified)* [QEMU].

(in-package :sys.virt.xtensa)

(defmodel lx200 :family virt_xtensa :role :machine
  :doc "Tensilica XT-AV200 / LX200 (NS16550A UART, FPGA regs, 16 MiB CFI pflash)"
  :features (:uart :fpga-regs :pflash)
  :ram-base #x00000000
  :ram-default-mib 96
  :uart-base #xFD050020
  :uart-irq 0
  :fpga-base #xFD020000
  :pflash-base #xF8000000
  :pflash-size #x01000000
  :virtio-base 0
  :virtio-stride 0
  :virtio-count 0
  :ecam-base 0
  :ecam-size 0)
