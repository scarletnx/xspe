;;;; pb540.lisp - Apple PowerBook 540 (1994, MC68LC040 @ 33 MHz, 640x480 GSC/CSC LCD, ESP SCSI, SONIC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macpwrbk030.cpp / blackbird): MC68LC040 @ 33 MHz,
;;;; 8 MiB DRAM, 1 MiB ROM window ($40800000), 640x480 4/8bpp GSC/CSC LCD ($50F20000),
;;;; VIA1 + VIA2 (Pratt), dual PMU, Z85C30 ESCC, NCR 53C96 ESP SCSI, DP83932 SONIC,
;;;; EASC/Singer sound, SWIM2.

(in-package :sys.mac)

(defmodel pb540 :family mac :role :machine
  :doc "Apple PowerBook 540 (MC68LC040 33 MHz, 8 MiB RAM, 640x480 LCD, VIA1/2, PMU, ESP, SONIC, SWIM2)"
  :features (:cpu-68lc040 :bus32 :via1 :via2 :scc :swim2 :scsi-esp :pmu :sonic
             :vid-gsc :snd-easc)
  :cpu :m68lc040
  :clock-hz 33000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask 0)
