;;;; quadra650.lisp - Apple Macintosh Quadra 650 / Centris 650 (1993, MC68040 @ 33 MHz).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macquadra800.cpp) & [QEMU] (q800.c facts):
;;;; MC68040 @ 33 MHz, 8 MiB DRAM (DJMEMC $50F0E000), 1 MiB ROM ($40800000),
;;;; DAFB video, VIA1 + VIA2, CUDA ADB, Z85C30 ESCC, NCR 53C96 ESP SCSI + PDMA,
;;;; DP83932 SONIC, EASC sound, SWIM2, 3 NuBus slots (Ch-Eh).

(in-package :sys.mac)

(defmodel quadra650 :family mac :role :machine
  :doc "Apple Macintosh Quadra 650 / Centris 650 (MC68040 33 MHz, DJMEMC, DAFB, VIA1/2, ESP, SONIC)"
  :features (:cpu-68040 :bus32 :djmemc :via1 :via2 :scc :swim2 :scsi-esp :cuda :sonic
             :vid-dafb :snd-easc :nubus)
  :cpu :m68040
  :clock-hz 33000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x39)
