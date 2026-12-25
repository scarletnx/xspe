;;;; isapc.lisp - Legacy IBM PC/AT ISA-only machine model (QEMU isapc equivalent).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM PC/AT ISA bus without PCI host bridge, I/O APIC, or ACPI PM ([IBMAT],
;;;; [QEMU-PC] isapc memory layout *(unverified)*).

(in-package :sys.pc)

(defmodel isapc :family pc :role :machine
  :doc "IBM PC/AT (ISA-only: dual 8259A PIC, 8254 PIT, MC146818 RTC, IDE, legacy VGA)"
  :features (:isa-only :fwcfg :vga :pflash)
  :pci-hole #xE0000000
  :ram-low-limit #xE0000000
  :max-ram-mib 3584
  :default-ram-mib 64
  :vga-devfn 0
  :ide-devfn 0
  :pm-devfn 0)
