;;;; virt.lisp - the LoongArch virt machine: its memory map and its interrupt inputs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [QEMU] (include/hw/loongarch/virt.h, include/hw/acpi/generic_event_device.h, hw/loongarch/virt.c). Physical
;;;; addresses; the interrupt numbers are the inputs of the PCH-PIC (QEMU's GSI less 64).

(in-package :sys.virt.loong)

(defmodel virt :family virt_loong :role :machine
  :doc "QEMU's LoongArch virt: EIOINTC, PCH-PIC, PCH-MSI, IPI, 4 ns16550a, LS7A RTC, ACPI GED, fw_cfg, 2 pflash, PCIe"
  :features (:la64 :eiointc :pch-pic :pch-msi :ipi :ns16550 :ged :ls7a-rtc :fwcfg :pflash :pcie)
  :low-size   #x10000000                 ; RAM from 0 to here
  :high-base  #x80000000                 ; and the rest from here
  :pic-base   #x10000000 :pic-size #x400
  :rtc-base   #x100D0100 :rtc-size #x100 :rtc-irq 6
  :ged-base   #x100E0000                 ; the event selector
  :ged-regs   #x100E001C
  :pio-base   #x18004000 :pio-size #xC000 :pio-offset #x4000
  :flash0     #x1C000000 :flash1 #x1D000000 :flash-size #x01000000
  :fwcfg-base #x1E020000 :fwcfg-size #x18
  :uart-base  #x1FE001E0 :uart-stride #x100 :uarts 4 :uart-irq 2
  :ecam-base  #x20000000 :ecam-size #x08000000
  :msi-base   #x2FF00000 :msi-first 32
  :pci-mem    #x40000000 :pci-mem-size #x40000000
  :pci-irq    16)
