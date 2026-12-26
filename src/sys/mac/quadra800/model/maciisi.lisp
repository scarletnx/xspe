;;;; maciisi.lisp - Apple Macintosh IIsi (1990, MC68030 @ 20 MHz, RBV video + Egret ADB).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac.cpp): MC68030 @ 20 MHz, 8 MiB DRAM, 512 KiB ROM,
;;;; RBV built-in video & pseudovia2 ($50F26000), VIA1 + Egret ADB/RTC MCU,
;;;; Z8530 SCC, SWIM, NCR 5380 SCSI, ASC sound, 1 NuBus/PDS slot (9h).

(in-package :sys.mac)

(defmodel maciisi :family mac :role :machine
  :doc "Apple Macintosh IIsi (MC68030 20 MHz, 8 MiB RAM, RBV video, Egret ADB, ASC, SCSI)"
  :features (:cpu-68030 :bus32 :via1 :rbv :scc :swim :scsi-5380 :egret :vid-rbv :snd-asc :nubus)
  :cpu :m68030
  :clock-hz 20000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00080000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x01)
