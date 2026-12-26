;;;; macse30.lisp - Apple Macintosh SE/30 (1989, MC68030 @ 15.6672 MHz, 8 MiB RAM, 256 KiB ROM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac.cpp): MC68030 + 68882 FPU, 32-bit I/O ($50F00000),
;;;; 8 MiB DRAM, 256 KiB ROM ($40800000), 512x342 1bpp slot-E VRAM ($FE000000),
;;;; VIA1 + VIA2, ADB, Z8530 SCC, SWIM, NCR 5380 SCSI, ASC sound ($50F14000).

(in-package :sys.mac)

(defmodel macse30 :family mac :role :machine
  :doc "Apple Macintosh SE/30 (MC68030 15.67 MHz, 8 MiB RAM, 512x342 Slot-E VRAM, VIA1/2, ASC, SCSI)"
  :features (:cpu-68030 :bus32 :via1 :via2 :scc :swim :scsi-5380 :adb :vid-se30 :snd-asc)
  :cpu :m68030
  :clock-hz 15667200
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00040000
  :screen-w 512
  :screen-h 342
  :nubus-mask #x20)
