;;;; quadra900.lisp - Apple Macintosh Quadra 900 (1991, MC68040 @ 25 MHz, dual ESP SCSI, dual IOPs, 5 NuBus).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macquadra700.cpp / mac.cpp): MC68040 @ 25 MHz,
;;;; 8 MiB DRAM, 1 MiB ROM ($40800000), DAFB video, VIA1 + VIA2, dual 6502 IOPs
;;;; (SCC + SWIM/ADB), dual NCR 53C96 ESP SCSI ($50F10000/$50F10400), DP83932 SONIC,
;;;; EASC sound, SWIM2, 5 NuBus slots (Ah-Eh).

(in-package :sys.mac)

(defmodel quadra900 :family mac :role :machine
  :doc "Apple Macintosh Quadra 900 (MC68040 25 MHz, DAFB, VIA1/2, dual IOPs, dual ESP SCSI, SONIC, 5 NuBus)"
  :features (:cpu-68040 :bus32 :via1 :via2 :iop :scc :swim2 :scsi-esp :scsi-dual-esp :adb :sonic
             :vid-dafb :snd-easc :nubus)
  :cpu :m68040
  :clock-hz 25000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x3F)
