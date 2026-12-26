;;;; macse.lisp - Apple Macintosh SE (1987, MC68000 @ 7.8336 MHz, 4 MiB RAM, 256 KiB ROM, ADB, NCR 5380 SCSI).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac128.cpp): MC68000 24-bit bus, 4 MiB DRAM,
;;;; 256 KiB ROM ($400000), 512x342 1bpp video, VIA1 with ADB transceiver,
;;;; Z8530 SCC, SWIM/IWM floppy, NCR 5380 SCSI ($580000), PWM sound.

(in-package :sys.mac)

(defmodel macse :family mac :role :machine
  :doc "Apple Macintosh SE (MC68000 7.83 MHz, 4 MiB RAM, 256 KiB ROM, ADB, NCR 5380 SCSI)"
  :features (:cpu-68000 :bus24 :via1 :scc :swim :scsi-5380 :adb :vid-compact :snd-pwm)
  :cpu :m68000
  :clock-hz 7833600
  :ram-size #x00400000
  :rom-base #x00400000
  :rom-max #x00040000
  :screen-w 512
  :screen-h 342
  :nubus-mask 0)
