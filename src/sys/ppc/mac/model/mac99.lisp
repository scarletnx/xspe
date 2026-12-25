;;;; mac99.lisp - Apple PowerMac3,1 (Core99 / mac99) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Core99 PowerPC Mac ([CHRP], [OPENPIC]): UniNorth PCI host bridge, KeyLargo
;;;; MacIO ASIC (OpenPIC/MPIC, Z8530 ESCC, VIA-PMU/ADB, KeyLargo ATA), PCI VGA.
;;;; QEMU mac99 physical map addresses and IRQ routing *(unverified)* from [QEMU].

(in-package :sys.ppcmac)

(defmodel mac99 :family ppcmac :role :machine
  :doc "Apple Core99 PowerPC Mac (mac99): UniNorth + OpenPIC + KeyLargo + PMU/ADB + PCI + ATA/VGA"
  :features (:core99 :uninorth :keylargo :openpic :pmu :adb :escc :ata :vga)
  :pvr #x000C0209
  :dram-mib 128
  :cpu-hz 400000000
  :tb-hz 25000000
  :pci-cfg-addr #xF2800000
  :pci-cfg-data #xF2C00000
  :pci-io-base  #xF2000000
  :macio-base   #x80000000
  :macio-size   #x00080000
  :ata-offset   #x0001F000
  :uninorth-reg #xF8000000
  :rom-addr     #xFFF00000)
