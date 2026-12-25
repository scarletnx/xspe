;;;; next-station.lisp - NeXTstation (25 MHz MC68040 monochrome slab) workstation model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [NEXTHW] and [MAME] (src/mame/next/next.cpp, nexts):
;;;; MC68040 at 25 MHz, 32 MiB DRAM at 04000000h, 128 KiB Boot ROM, MegaPixel
;;;; 1120x832 2-bpp monochrome display at 0B000000h, MCS1850 RTC, NCR 53C90 SCSI,
;;;; 82077AA floppy, Z8530 SCC, MB8795 Ethernet, DSP56001, Soundbox/KMS.
;;;; SCR1 ID bits *(unverified)*.

(in-package :sys.next)

(defmodel next-station :family next :role :machine
  :doc "NeXTstation (MC68040): 25 MHz 68040, 32 MiB DRAM, MegaPixel 1120x832 mono, MCS1850 RTC, SCSI/Floppy"
  :features (:m68040 :mono :mcs1850 :floppy :slab)
  :cpu-hz 25000000
  :ram-size #x02000000
  :scr1-id #x00021002
  :vram-addr #x0B000000
  :vram-size #x00040000)
