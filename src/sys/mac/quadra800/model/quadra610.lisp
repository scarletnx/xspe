;;;; quadra610.lisp - Apple Macintosh Quadra 610 / Centris 610 (1993, MC68LC040 @ 25 MHz).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macquadra800.cpp) & [QEMU] (q800.c facts):
;;;; MC68LC040 @ 25 MHz, 8 MiB DRAM (DJMEMC $50F0E000), 1 MiB ROM ($40800000),
;;;; DAFB video ($F9000000/$F9800000), VIA1 + VIA2, Egret/CUDA ADB, Z85C30 ESCC,
;;;; NCR 53C96 ESP SCSI + PDMA, DP83932 SONIC ($50F0A000), EASC sound, SWIM2.

(in-package :sys.mac)

(defmodel quadra610 :family mac :role :machine
  :doc "Apple Macintosh Quadra 610 / Centris 610 (MC68LC040 25 MHz, DJMEMC, DAFB, VIA1/2, ESP, SONIC)"
  :features (:cpu-68lc040 :bus32 :djmemc :via1 :via2 :scc :swim2 :scsi-esp :cuda :sonic
             :vid-dafb :snd-easc :nubus)
  :cpu :m68lc040
  :clock-hz 25000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x09)
