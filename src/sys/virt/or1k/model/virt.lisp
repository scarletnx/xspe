;;;; virt.lisp - OpenRISC 1000 Virt machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map and IRQ numbers follow QEMU's hw/openrisc/virt.c *(unverified)* [QEMU].

(in-package :sys.virt.or1k)

(defmodel virt :family virt_or1k :role :machine
  :doc "OpenRISC Virt (OMPIC, NS16550A, Goldfish RTC, SiFive Test/syscon, PCIe ECAM, 8 VirtIO-MMIO)"
  :features (:ompic :uart :rtc :sftest :virtio-mmio :pcie :fdt)
  :ram-base #x00000000
  :ram-default-mib 128
  :uart-base #x90000000
  :uart-irq 2
  :eth-base 0
  :rtc-base #x96005000
  :rtc-irq 3
  :sftest-base #x96007000
  :ompic-base #x98000000
  :ompic-irq 1
  :virtio-base #x9C000000
  :virtio-stride #x200
  :virtio-count 8
  :virtio-irq-base 4
  :ecam-base #xB0000000
  :ecam-size #x10000000)
