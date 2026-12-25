;;;; virt.lisp - LoongArch64 Virt machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map and IRQ wiring follow QEMU's hw/loongarch/virt.c *(unverified)* [QEMU]
;;;; with NS16550A UART, PCH-PIC, EIOINTC, ACPI GED, fw_cfg, CFI pflash, PCIe ECAM
;;;; and VirtIO-MMIO/PCI [VIRTIO12].

(in-package :sys.virt.loong)

(defmodel virt :family virt_loong :role :machine
  :doc "LoongArch64 Virt (PCH-PIC, EIOINTC, NS16550A, ACPI GED, fw_cfg, pflash, PCIe ECAM, VirtIO)"
  :features (:la64 :pch-pic :eiointc :ns16550 :ged :rtc :fwcfg :pflash :pcie :virtio-mmio)
  :ram-base #x00000000
  :ram-default-mib 128
  :pch-pic-base #x10000000
  :rtc-base #x100D0100
  :ged-base #x100E0000
  :virtio-base #x100F0000
  :virtio-stride #x200
  :virtio-count 8
  :pflash0-base #x1C000000
  :pflash1-base #x1D000000
  :pflash-size #x01000000
  :fwcfg-base #x1E020000
  :uart-base #x1FE001E0
  :uart-irq 2
  :ecam-base #x20000000
  :ecam-size #x10000000)
