;;;; pb170.lisp - Apple PowerBook 170 (1991, MC68030 @ 25 MHz + 68882 FPU, 640x400 1bpp active LCD).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macpwrbk030.cpp): MC68030 @ 25 MHz + 68882 FPU,
;;;; 8 MiB DRAM, 1 MiB ROM ($40800000), 640x400 1bpp LCD ($FEE08000),
;;;; VIA1 + VIA2 (Jaws ASIC), PMU, Z8530 SCC, SWIM, NCR 5380 SCSI, EASC sound.

(in-package :sys.mac)

(defmodel pb170 :family mac :role :machine
  :doc "Apple PowerBook 170 (MC68030 25 MHz, 8 MiB RAM, 640x400 1bpp active LCD, VIA1/2, PMU, EASC)"
  :features (:cpu-68030 :bus32 :via1 :via2 :scc :swim :scsi-5380 :pmu :vid-gsc :snd-easc)
  :cpu :m68030
  :clock-hz 25000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 400
  :nubus-mask 0)
