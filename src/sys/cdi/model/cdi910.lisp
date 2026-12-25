;;;; cdi910.lisp - Philips CD-i 910 (Mono-I NTSC) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (src/mame/philips/cdi.cpp, cdi910):
;;;; North American NTSC flagship: SCC68070 at 15.5 MHz, 1 MiB RAM (2 x 512 KiB),
;;;; 512 KiB System ROM, 8 KiB MK48T08 NVRAM, NTSC 60 Hz (262 lines, 240 visible),
;;;; optional DVC cartridge. Model-specific timing constants *(unverified)*.

(in-package :sys.cdi)

(defmodel cdi910 :family cdi :role :machine
  :doc "Philips CD-i 910 (Mono-I NTSC): SCC68070 15.5 MHz, 1 MiB RAM, NTSC 60 Hz, MCD212 + CDIC + SLAVE"
  :features (:ntsc :mono1 :dvc-slot)
  :cpu-hz 15500000
  :ram-banks 2
  :rom-size #x00080000
  :lines-per-frame 262
  :vdisp-lines 240
  :vdisp-start 16
  :frame-hz 60
  :slave-id #x91)
