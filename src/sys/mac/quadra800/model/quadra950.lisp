;;;; quadra950.lisp - Apple Macintosh Quadra 950 (1992, MC68040 @ 33 MHz, dual ESP SCSI, dual IOPs, 5 NuBus).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macquadra700.cpp / mac.cpp): MC68040 @ 33 MHz,
;;;; 8 MiB DRAM, 1 MiB ROM ($40800000), DAFB 33 MHz video, VIA1 + VIA2, dual IOPs,
;;;; dual NCR 53C96 ESP SCSI ($50F10000/$50F10400), DP83932 SONIC, EASC, SWIM2, 5 NuBus.

(in-package :sys.mac)

(defmodel quadra950 :family mac :role :machine
  :doc "Apple Macintosh Quadra 950 (MC68040 33 MHz, DAFB, VIA1/2, dual IOPs, dual ESP SCSI, SONIC, 5 NuBus)"
  :features (:cpu-68040 :bus32 :via1 :via2 :iop :scc :swim2 :scsi-esp :scsi-dual-esp :adb :sonic
             :vid-dafb :snd-easc :nubus)
  :cpu :m68040
  :clock-hz 33000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x3F)
