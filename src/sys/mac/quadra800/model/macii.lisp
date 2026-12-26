;;;; macii.lisp - Apple Macintosh II (1987, MC68020 @ 15.6672 MHz, 8 MiB RAM, 6 NuBus slots).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macii.cpp / mac.cpp): MC68020 + 68881 FPU + 68851 PMMU,
;;;; 8 MiB DRAM, 256 KiB ROM ($40800000), VIA1 + VIA2, ADB, Z8530 SCC, IWM,
;;;; NCR 5380 SCSI ($50F10000), ASC sound ($50F14000), 6 NuBus slots (9h-Eh).

(in-package :sys.mac)

(defmodel macii :family mac :role :machine
  :doc "Apple Macintosh II (MC68020 15.67 MHz, 8 MiB RAM, 6 NuBus slots, VIA1/2, ASC, NCR 5380 SCSI)"
  :features (:cpu-68020 :bus32 :via1 :via2 :scc :iwm :scsi-5380 :adb :vid-dafb :snd-asc :nubus)
  :cpu :m68020
  :clock-hz 15667200
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00040000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x3F)
