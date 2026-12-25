;;;; sg1000.lisp - Sega SG-1000 (1 KiB Work RAM, TMS9918A, SN76489, i8255) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Original Sega SG-1000 / SG-1000 II: 1 KiB Work RAM mirrored across C000h-FFFFh,
;;;; TMS9918A VDP, SN76489 PSG, dual active-low joysticks on i8255 ports DCh/DDh
;;;; [MAME src/mame/sega/sg1000.cpp].

(in-package :sys.sg1000)

(defmodel sg1000 :family sg1000 :role :machine
  :doc "Sega SG-1000: 1 KiB RAM, TMS9918A, SN76489, i8255 joysticks"
  :ram-mirror #x400
  :features (:ntsc :sg1000))
