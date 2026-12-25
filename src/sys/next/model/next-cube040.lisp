;;;; next-cube040.lisp - NeXTcube (25 MHz MC68040) workstation model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [NEXTHW] and [MAME] (src/mame/next/next.cpp, nextcube):
;;;; MC68040 at 25 MHz, 64 MiB DRAM at 04000000h, 128 KiB Boot ROM at 01000000h,
;;;; MegaPixel 1120x832 2-bpp monochrome display at 0B000000h, MCS1850 RTC,
;;;; NCR 53C90 SCSI, 82077AA floppy, Canon MO, Z8530 SCC, MB8795 Ethernet,
;;;; DSP56001 host interface, Soundbox/KMS. SCR1 ID bits *(unverified)*.

(in-package :sys.next)

(defmodel next-cube040 :family next :role :machine
  :doc "NeXTcube (MC68040): 25 MHz 68040, 64 MiB DRAM, MegaPixel 1120x832 mono, MCS1850 RTC, SCSI/MO/Floppy"
  :features (:m68040 :mono :mcs1850 :floppy :mo :cube)
  :cpu-hz 25000000
  :ram-size #x04000000
  :scr1-id #x00011002
  :vram-addr #x0B000000
  :vram-size #x00040000)
