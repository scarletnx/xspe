;;;; pb180.lisp - Apple PowerBook 180 (1992, MC68030 @ 33 MHz, 640x400 4bpp GSC LCD, PMU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macpwrbk030.cpp): MC68030 @ 33 MHz + 68882 FPU,
;;;; 8 MiB DRAM, 1 MiB ROM ($40800000), GSC 4bpp greyscale LCD ($50F20000 / VRAM $60000000),
;;;; VIA1 + VIA2 (Niagra), PMU, Z8530 SCC, SWIM, NCR 5380 SCSI, EASC sound.

(in-package :sys.mac)

(defmodel pb180 :family mac :role :machine
  :doc "Apple PowerBook 180 (MC68030 33 MHz, 8 MiB RAM, 640x400 4bpp GSC LCD, VIA1/2, PMU, EASC)"
  :features (:cpu-68030 :bus32 :via1 :via2 :scc :swim :scsi-5380 :pmu :vid-gsc :snd-easc)
  :cpu :m68030
  :clock-hz 33000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 400
  :nubus-mask 0)
