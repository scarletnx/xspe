;;;; xenfv.lisp - Xen HVM-style i440FX PC machine model (QEMU xenfv equivalent).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel 440FX / PIIX3 platform plus Xen Platform PCI device (00:03.0, 5853:0001)
;;;; per [440FX], [PIIX3], and [QEMU-PC] xenfv *(unverified)*.

(in-package :sys.pc)

(defmodel xenfv :family pc :role :machine
  :doc "PC XenFV (i440FX + PIIX3 + APIC + ACPI + Xen Platform PCI 5853:0001)"
  :features (:pci :i440fx :piix3 :apic :acpi :fwcfg :vga :pflash :xen-platform)
  :pci-hole #xC0000000
  :ram-low-limit #xC0000000
  :max-ram-mib 129024
  :default-ram-mib 128
  :vga-devfn 16
  :ide-devfn 9
  :pm-devfn 11)
