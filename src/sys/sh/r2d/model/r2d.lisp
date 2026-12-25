;;;; r2d.lisp - Renesas R2D-PLUS (RTS7751R2D Plus, SH7751R) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SH7751R with 64 MiB SDRAM at 0x0C000000, 16 MiB flash at 0x00000000, R2D FPGA
;;;; at 0x04000000, SM501 at 0x10000000/0x13E00000, CF/ATA at 0x14001000, and PCI at
;;;; 0xFE200000 per [R2DPLUS], [SH7751R], and [QEMU] hw/sh4/r2d.c *(unverified)*.

(in-package :sys.r2d)

(defmodel r2d :family r2d :role :machine
  :doc "Renesas R2D-PLUS (SH7751R, FPGA IRL, SM501, PCI, CF/ATA, 64 MiB SDRAM)"
  :features (:sh7751r :fpga-irl :sm501 :pci :ata :pflash :fb)
  :ram-size #x04000000
  :ram2-size 0
  :rom-size #x01000000
  :default-entry #x8C001000)
