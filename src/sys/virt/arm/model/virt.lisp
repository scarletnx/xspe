;;;; virt.lisp - ARM Virt (AArch64, GICv3) machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map and SPI assignments follow QEMU's hw/arm/virt.c *(unverified)* [QEMU],
;;;; using Arm GICv3, PrimeCell PL011/PL031/PL061, CFI pflash, fw_cfg, PCIe ECAM,
;;;; 32 VirtIO-MMIO slots [VIRTIO12] and Arm PSCI 1.0.

(in-package :sys.virt.arm)

(defmodel virt :family virt_arm :role :machine
  :doc "ARM Virt (AArch64, GICv3, PL011, PL031, PL061, pflash, fw_cfg, PCIe ECAM, 32 VirtIO-MMIO)"
  :features (:arch64 :gicv3 :pl011 :pl031 :pl061 :pflash :fwcfg :pcie :virtio-mmio :psci :fdt)
  :ram-base #x40000000
  :ram-default-mib 128
  :pflash0-base #x00000000
  :pflash1-base #x04000000
  :pflash-size #x04000000
  :gicd-base #x08000000
  :gicc-base #x08010000
  :gicr-base #x080A0000
  :uart-base #x09000000
  :uart-spi 1
  :rtc-base #x09010000
  :rtc-spi 2
  :fwcfg-base #x09020000
  :gpio-base #x09030000
  :gpio-spi 7
  :virtio-base #x0A000000
  :virtio-stride #x200
  :virtio-count 32
  :virtio-spi-base 16
  :ecam-base #x3F000000
  :ecam-size #x01000000
  :ahci-base 0
  :ahci-spi 0
  :xhci-base 0
  :xhci-spi 0
  :bochs-base 0)
