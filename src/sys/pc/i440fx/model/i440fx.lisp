;;;; i440fx.lisp - Intel 440FX / PIIX3 PC machine model (QEMU pc-i440fx equivalent).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel 82441FX PMC ([440FX]) + 82371SB PIIX3 ([PIIX3]) + 82371AB PIIX4 PM ([PIIX4]);
;;;; 3 GiB PCI hole (0xC0000000) and slot assignment follow [QEMU-PC] *(unverified)*.

(in-package :sys.pc)

(defmodel i440fx :family pc :role :machine
  :doc "PC (Intel 440FX PMC + PIIX3 ISA/IDE + PIIX4 ACPI PM + APIC)"
  :features (:pci :i440fx :piix3 :apic :acpi :fwcfg :vga :pflash)
  :pci-hole #xC0000000
  :ram-low-limit #xC0000000
  :max-ram-mib 129024
  :default-ram-mib 128
  :vga-devfn 16
  :ide-devfn 9
  :pm-devfn 11)
