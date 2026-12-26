;;;; macplus.lisp - Apple Macintosh Plus (1986, MC68000 @ 7.8336 MHz, 4 MiB RAM, 128 KiB ROM, NCR 5380 SCSI).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac128.cpp): MC68000 24-bit bus, 1-4 MiB DRAM
;;;; (4 MiB configured), 128 KiB ROM ($400000), 512x342 1bpp video at $3FA700,
;;;; VIA ($EFE1FE), Z8530 SCC ($9FFFF8/$BFFFF9), IWM ($DFE1FF), NCR 5380 SCSI ($580000).

(in-package :sys.mac)

(defmodel macplus :family mac :role :machine
  :doc "Apple Macintosh Plus (MC68000 7.83 MHz, 4 MiB RAM, 512x342 1bpp, VIA, SCC, IWM, NCR 5380 SCSI)"
  :features (:cpu-68000 :bus24 :via1 :scc :iwm :scsi-5380 :kybd-via :vid-compact :snd-pwm)
  :cpu :m68000
  :clock-hz 7833600
  :ram-size #x00400000
  :rom-base #x00400000
  :rom-max #x00020000
  :screen-w 512
  :screen-h 342
  :nubus-mask 0)
