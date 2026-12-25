;;;; next-cube030.lisp - NeXT Computer / NeXTcube (25 MHz MC68030) workstation model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [NEXTHW] and [MAME] (src/mame/next/next.cpp, nextc):
;;;; MC68030 + MC68882 FPU at 25 MHz, 16 MiB DRAM at 04000000h, 128 KiB Boot ROM,
;;;; MegaPixel 1120x832 2-bpp monochrome display at 0B000000h, MC68HC68T1 RTC,
;;;; NCR 53C90 SCSI, Canon MO, Z8530 SCC, MB8795 Ethernet, DSP56001, Soundbox.
;;;; SCR1 ID bits *(unverified)*.

(in-package :sys.next)

(defmodel next-cube030 :family next :role :machine
  :doc "NeXT Computer / NeXTcube (MC68030): 25 MHz 68030+68882, 16 MiB DRAM, MegaPixel mono, MC68HC68T1 RTC"
  :features (:m68030 :mono :mc68hc68t1 :mo :cube)
  :cpu-hz 25000000
  :ram-size #x01000000
  :scr1-id #x00001000
  :vram-addr #x0B000000
  :vram-size #x00040000)
