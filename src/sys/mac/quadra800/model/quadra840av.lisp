;;;; quadra840av.lisp - Apple Macintosh Quadra 840AV (1993, MC68040 @ 40 MHz, Civic video, PSC DMA, MACE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macquadra800.cpp / cyclone): MC68040 @ 40 MHz,
;;;; 8 MiB DRAM, 1 MiB ROM window ($40800000), Civic video ($F9000000/$50F36000),
;;;; PSC DMA ($50F31000), VIA1 + VIA2, CUDA ADB, Z85C30 ESCC, NCR 53C96 ESP SCSI,
;;;; MACE Ethernet ($50F18000), EASC/Singer sound ($50F14000), SWIM2, 3 NuBus slots.

(in-package :sys.mac)

(defmodel quadra840av :family mac :role :machine
  :doc "Apple Macintosh Quadra 840AV (MC68040 40 MHz, Civic video, PSC DMA, CUDA, ESP SCSI, MACE, SWIM2)"
  :features (:cpu-68040 :bus32 :psc :via1 :via2 :scc :swim2 :scsi-esp :cuda :mace
             :vid-civic :snd-easc :nubus)
  :cpu :m68040
  :clock-hz 40000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x39)
