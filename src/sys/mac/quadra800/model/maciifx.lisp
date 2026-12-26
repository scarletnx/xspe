;;;; maciifx.lisp - Apple Macintosh IIfx (1990, MC68030 @ 40 MHz, OSS + dual 6502 IOPs).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac.cpp / maciifx): MC68030 @ 40 MHz + 68882 FPU,
;;;; 8 MiB DRAM, 512 KiB ROM ($40800000), OSS interrupt controller ($50F1A000),
;;;; dual 6502 IOPs (SCC IOP $50F04000, SWIM/ADB IOP $50F16000), VIA1,
;;;; NCR 53C80 SCSI DMA ($50F10000), ASC sound, 6 NuBus slots (9h-Eh).

(in-package :sys.mac)

(defmodel maciifx :family mac :role :machine
  :doc "Apple Macintosh IIfx (MC68030 40 MHz, 8 MiB RAM, OSS + dual IOPs, 6 NuBus slots, ASC, SCSI)"
  :features (:cpu-68030 :bus32 :via1 :oss :iop :scc :swim :scsi-5380 :adb :vid-dafb :snd-asc :nubus)
  :cpu :m68030
  :clock-hz 40000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00080000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x3F)
