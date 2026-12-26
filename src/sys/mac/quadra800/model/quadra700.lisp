;;;; quadra700.lisp - Apple Macintosh Quadra 700 (1991, MC68040 @ 25 MHz, DAFB, ESP SCSI, SONIC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macquadra700.cpp): MC68040 @ 25 MHz, 8 MiB DRAM,
;;;; 1 MiB ROM ($40800000), DAFB video ($F9000000/$F9800000), VIA1 + VIA2,
;;;; ADB transceiver, Z85C30 ESCC, NCR 53C96 ESP SCSI + PDMA, DP83932 SONIC,
;;;; EASC sound, SWIM, 2 NuBus slots (Dh-Eh).

(in-package :sys.mac)

(defmodel quadra700 :family mac :role :machine
  :doc "Apple Macintosh Quadra 700 (MC68040 25 MHz, DAFB, VIA1/2, ESP SCSI, SONIC, EASC, 2 NuBus)"
  :features (:cpu-68040 :bus32 :via1 :via2 :scc :swim :scsi-esp :adb :sonic
             :vid-dafb :snd-easc :nubus)
  :cpu :m68040
  :clock-hz 25000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x31)
