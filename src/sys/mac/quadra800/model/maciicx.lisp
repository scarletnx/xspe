;;;; maciicx.lisp - Apple Macintosh IIcx (1989, MC68030 @ 15.6672 MHz, 8 MiB RAM, 3 NuBus slots).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macii.cpp): MC68030 + 68882 FPU, 8 MiB DRAM,
;;;; 256 KiB ROM ($40800000), VIA1 + VIA2, ADB, Z8530 SCC, SWIM, NCR 5380 SCSI,
;;;; ASC sound, 3 NuBus slots (9h-Bh).

(in-package :sys.mac)

(defmodel maciicx :family mac :role :machine
  :doc "Apple Macintosh IIcx (MC68030 15.67 MHz, 8 MiB RAM, 3 NuBus slots, VIA1/2, SWIM, ASC, SCSI)"
  :features (:cpu-68030 :bus32 :via1 :via2 :scc :swim :scsi-5380 :adb :vid-dafb :snd-asc :nubus)
  :cpu :m68030
  :clock-hz 15667200
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00040000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x07)
