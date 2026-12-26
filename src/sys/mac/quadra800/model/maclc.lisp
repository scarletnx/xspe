;;;; maclc.lisp - Apple Macintosh LC (1990, MC68020 @ 15.6672 MHz, V8 video/memory ASIC, Egret).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (maclc.cpp): MC68020 @ 15.67 MHz, 8 MiB DRAM,
;;;; 512 KiB ROM ($40800000), V8 video/pseudovia2 ($50F26000, VRAM $F9000000),
;;;; VIA1 + Egret ADB/RTC, Z8530 SCC, SWIM, NCR 5380 SCSI, ASC sound.

(in-package :sys.mac)

(defmodel maclc :family mac :role :machine
  :doc "Apple Macintosh LC (MC68020 15.67 MHz, 8 MiB RAM, V8 video/pseudovia2, Egret, ASC, SCSI)"
  :features (:cpu-68020 :bus32 :via1 :rbv :v8 :scc :swim :scsi-5380 :egret :vid-v8 :snd-asc)
  :cpu :m68020
  :clock-hz 15667200
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00080000
  :screen-w 640
  :screen-h 480
  :nubus-mask 0)
