;;;; virt32.lisp - ARM Virt (AArch32 Cortex-A15 / ARMv7-A, GICv2) machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 32-bit ARMv7-A Virt platform using isa.a32 (a9sys model) and GICv2;
;;;; memory map follows QEMU's hw/arm/virt.c *(unverified)* [QEMU].

(in-package :sys.virt.arm)

(defmodel virt32 :family virt_arm :role :machine
  :doc "ARM Virt 32-bit (AArch32 ARMv7-A, GICv2, PL011, PL031, PL061, pflash, fw_cfg, 32 VirtIO-MMIO)"
  :features (:arch32 :gicv2 :pl011 :pl031 :pl061 :pflash :fwcfg :pcie :virtio-mmio :psci :fdt)
  :ram-base #x40000000
  :ram-default-mib 128
  :pflash0-base #x00000000
  :pflash1-base #x04000000
  :pflash-size #x04000000
  :gicd-base #x08000000
  :gicc-base #x08010000
  :gicr-base 0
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
