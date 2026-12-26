;;;; maciici.lisp - Apple Macintosh IIci (1989, MC68030 @ 25 MHz, 8 MiB RAM, RBV built-in video).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac.cpp / macii.cpp): MC68030 + 68882 FPU, 8 MiB DRAM,
;;;; 512 KiB ROM ($40800000), RBV (RAM-Based Video + pseudovia2 at $50F26000),
;;;; VIA1, ADB, Z8530 SCC, SWIM, NCR 5380 SCSI, ASC sound, 3 NuBus slots (Ch-Eh).

(in-package :sys.mac)

(defmodel maciici :family mac :role :machine
  :doc "Apple Macintosh IIci (MC68030 25 MHz, 8 MiB RAM, RBV built-in video & pseudovia2, ASC, SCSI)"
  :features (:cpu-68030 :bus32 :via1 :rbv :scc :swim :scsi-5380 :adb :vid-rbv :snd-asc :nubus)
  :cpu :m68030
  :clock-hz 25000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00080000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x38)
