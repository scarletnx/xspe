;;;; next-station-color.lisp - NeXTstation Color (25/33 MHz MC68040) workstation model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [NEXTHW] and [MAME] (src/mame/next/next.cpp, nextsc):
;;;; MC68040 at 25 MHz (Turbo 33 MHz), 32 MiB DRAM at 04000000h, 128 KiB Boot ROM,
;;;; 1120x832 12-bit RGB444x / 16-bit colour VRAM at 0C000000h (2 MiB) + Bt463
;;;; RAMDAC, MCS1850 RTC, NCR 53C90 SCSI, 82077AA floppy, Z8530 SCC, MB8795
;;;; Ethernet, DSP56001 host interface, Soundbox/KMS. SCR1 ID bits *(unverified)*.

(in-package :sys.next)

(defmodel next-station-color :family next :role :machine
  :doc "NeXTstation Color (MC68040): 25 MHz 68040, 32 MiB DRAM, 1120x832 12-bit color VRAM + Bt463, MCS1850 RTC"
  :features (:m68040 :color :mcs1850 :floppy :slab)
  :cpu-hz 25000000
  :ram-size #x02000000
  :scr1-id #x00031002
  :vram-addr #x0C000000
  :vram-size #x00200000)
