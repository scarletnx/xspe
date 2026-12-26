;;;; maclc3.lisp - Apple Macintosh LC III (1993, MC68030 @ 25 MHz, Sonora video/memory/sound ASIC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (maclc3.cpp / mac.cpp): MC68030 @ 25 MHz, 8 MiB DRAM,
;;;; 1 MiB ROM ($40800000), Sonora video/memory/pseudovia2 ($50F26000/$50F28000,
;;;; VRAM $F9000000 1/2/4/8/16bpp), VIA1 + Egret ADB, Z8530 SCC, SWIM2, NCR 5380 SCSI,
;;;; Sonora EASC sound ($50F14000).

(in-package :sys.mac)

(defmodel maclc3 :family mac :role :machine
  :doc "Apple Macintosh LC III (MC68030 25 MHz, 8 MiB RAM, Sonora video/pseudovia2/EASC, Egret, SWIM2)"
  :features (:cpu-68030 :bus32 :via1 :rbv :sonora :scc :swim2 :scsi-5380 :egret :vid-sonora :snd-easc)
  :cpu :m68030
  :clock-hz 25000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask 0)
