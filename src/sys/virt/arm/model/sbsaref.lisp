;;;; sbsaref.lisp - ARM SBSA Reference platform (AArch64, GICv3, AHCI, xHCI, Bochs VBE, PCIe ECAM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Server Base System Architecture Reference platform: memory map follows
;;;; QEMU's hw/arm/sbsa-ref.c *(unverified)* [QEMU] with Arm GICv3, PL011,
;;;; PL031, CFI pflash, AHCI SATA, xHCI USB, Bochs VBE and PCIe ECAM.

(in-package :sys.virt.arm)

(defmodel sbsaref :family virt_arm :role :machine
  :doc "ARM SBSA Reference (AArch64, GICv3, PL011, PL031, CFI pflash, AHCI, xHCI, Bochs VBE, PCIe ECAM)"
  :features (:arch64 :gicv3 :sbsa :pl011 :pl031 :pflash :ahci :xhci :bochs :pcie :psci)
  :ram-base #x10000000000
  :ram-default-mib 256
  :pflash0-base #x00000000
  :pflash1-base #x10000000
  :pflash-size #x10000000
  :gicd-base #x40060000
  :gicc-base 0
  :gicr-base #x40080000
  :uart-base #x60000000
  :uart-spi 1
  :rtc-base #x60010000
  :rtc-spi 2
  :fwcfg-base 0
  :gpio-base 0
  :gpio-spi 0
  :virtio-base 0
  :virtio-stride 0
  :virtio-count 0
  :virtio-spi-base 0
  :ecam-base #xF0000000
  :ecam-size #x10000000
  :ahci-base #x60100000
  :ahci-spi 10
  :xhci-base #x60110000
  :xhci-spi 11
  :bochs-base #x60120000)
