;;;; g3beige.lisp - Apple PowerMac G3 Beige (Gossamer / g3beige) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; OldWorld PowerMac G3 Beige ([CHRP]): Grackle (MPC106) PCI host bridge,
;;;; Heathrow MacIO ASIC (dual-bank Heathrow PIC, Z8530 ESCC, CUDA VIA/ADB,
;;;; Heathrow ATA), PCI VGA. QEMU g3beige physical addresses *(unverified)* from [QEMU].

(in-package :sys.ppcmac)

(defmodel g3beige :family ppcmac :role :machine
  :doc "Apple PowerMac G3 Beige (g3beige): Grackle PCI + Heathrow PIC + CUDA/ADB + ESCC + ATA/VGA"
  :features (:g3beige :grackle :heathrow :cuda :adb :escc :ata :vga)
  :pvr #x00080202
  :dram-mib 128
  :cpu-hz 266000000
  :tb-hz 16666666
  :pci-cfg-addr #xFEC00000
  :pci-cfg-data #xFEE00000
  :pci-io-base  #xFE000000
  :macio-base   #x80800000
  :macio-size   #x00080000
  :ata-offset   #x00020000
  :uninorth-reg 0
  :rom-addr     #xFFF00000)
