;;;; va2.lisp - Sega Dreamcast VA2/VA2.1 (integrated GD-ROM ASIC, no MIL-CD) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Late retail Sega Dreamcast VA2/VA2.1 board: SH-4 at 200 MHz, 16 MiB Main RAM,
;;;; 8 MiB VRAM, 2 MiB AICA Sound RAM, 128 KiB Macronix Flash ROM (MX29LV002T, [MX29LV002T]),
;;;; GD-ROM controller integrated into Holly ASIC (MIL-CD boot disabled in BIOS)
;;;; *(unverified: from [WASHDC])*.

(in-package :sys.dreamcast)

(defmodel va2 :family dreamcast :role :machine
  :doc "Sega Dreamcast VA2 (late retail): integrated GD-ROM ASIC, 16 MiB RAM, 8 MiB VRAM, 2 MiB AICA RAM"
  :sb-rev #x0000000B
  :pvr-rev #x00000011
  :ram-bytes #x01000000
  :vram-bytes #x00800000
  :aica-ram-bytes #x00200000
  :cable-type 0
  :flash-mfr #xC2
  :flash-dev #xB0
  :lines 525
  :features (:ntsc :va2 :3v3-g1 :integrated-gdrom :consumer))
