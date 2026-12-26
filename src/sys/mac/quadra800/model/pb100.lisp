;;;; pb100.lisp - Apple PowerBook 100 (1991, MC68000 @ 15.6672 MHz, 4 MiB RAM, 640x400 1bpp LCD, PMU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macprtb.cpp): MC68000 24-bit bus @ 15.67 MHz,
;;;; 4 MiB RAM, 256 KiB ROM ($400000), 640x400 1bpp LCD ($FA0000), VIA1 + PMU
;;;; power manager, Z8530 SCC, SWIM, NCR 5380 SCSI, ASC sound.

(in-package :sys.mac)

(defmodel pb100 :family mac :role :machine
  :doc "Apple PowerBook 100 (MC68000 15.67 MHz, 4 MiB RAM, 640x400 1bpp LCD, PMU, ASC, SCSI)"
  :features (:cpu-68000 :bus24 :via1 :scc :swim :scsi-5380 :pmu :vid-gsc :snd-asc)
  :cpu :m68000
  :clock-hz 15667200
  :ram-size #x00400000
  :rom-base #x00400000
  :rom-max #x00040000
  :screen-w 640
  :screen-h 400
  :nubus-mask 0)
