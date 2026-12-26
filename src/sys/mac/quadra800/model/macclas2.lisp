;;;; macclas2.lisp - Apple Macintosh Classic II (1991, MC68030 @ 15.6672 MHz, 8 MiB RAM, 512 KiB ROM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (maclc.cpp / mac.cpp): MC68030, 8 MiB DRAM, 512 KiB ROM,
;;;; 512x342 1bpp built-in video (Eagle/VISA), VIA1 + RBV/VISA pseudovia2 ($50F26000),
;;;; Egret ADB/RTC, Z8530 SCC, SWIM, NCR 5380 SCSI, EASC sound.

(in-package :sys.mac)

(defmodel macclas2 :family mac :role :machine
  :doc "Apple Macintosh Classic II (MC68030 15.67 MHz, 8 MiB RAM, 512x342 1bpp, VIA1+RBV, Egret, EASC)"
  :features (:cpu-68030 :bus32 :via1 :rbv :scc :swim :scsi-5380 :egret :vid-compact :snd-easc)
  :cpu :m68030
  :clock-hz 15667200
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00080000
  :screen-w 512
  :screen-h 342
  :nubus-mask 0)
