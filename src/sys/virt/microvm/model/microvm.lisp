;;;; microvm.lisp - QEMU x86-64 MicroVM machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Minimal x86-64 virtual machine without PCI/VGA/i8259: LAPIC, IOAPIC, COM1 UART,
;;;; MC146818 RTC, fw_cfg, 8 VirtIO-MMIO slots and ACPI GED reset/shutdown.
;;;; Addresses and GSIs follow QEMU's hw/i386/microvm.c *(unverified)* [QEMU].

(in-package :sys.virt.microvm)

(defmodel microvm :family virt_microvm :role :machine
  :doc "x86-64 MicroVM (LAPIC, IOAPIC, COM1 NS16550A, RTC, fw_cfg, 8 VirtIO-MMIO, GED)"
  :features (:x86-64 :lapic :ioapic :uart :rtc :fwcfg :virtio-mmio :ged)
  :ram-default-mib 128
  :ioapic-base #xFEC00000
  :lapic-base #xFEE00000
  :virtio-base #xFEB00000
  :virtio-stride #x200
  :virtio-count 8
  :virtio-gsi-base 5
  :uart-port #x3F8
  :uart-gsi 4
  :rtc-port #x70
  :rtc-gsi 8
  :fwcfg-port #x510
  :ged-port #x600)
