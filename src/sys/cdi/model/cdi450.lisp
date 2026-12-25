;;;; cdi450.lisp - Philips CD-i 450 (Mono-IV PAL) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (src/mame/philips/cdi.cpp, cdi450):
;;;; SCC68070 at 15.5 MHz, 1 MiB RAM, 512 KiB System ROM, 8 KiB MK48T08 NVRAM,
;;;; Mono-IV board with dual controller ports, PAL 50 Hz display, optional DVC.
;;;; Model-specific timing constants *(unverified)*.

(in-package :sys.cdi)

(defmodel cdi450 :family cdi :role :machine
  :doc "Philips CD-i 450 (Mono-IV): SCC68070 15.5 MHz, 1 MiB RAM, PAL 50 Hz, MCD212 + CDIC + SLAVE"
  :features (:pal :mono4 :dvc-slot)
  :cpu-hz 15500000
  :ram-banks 2
  :rom-size #x00080000
  :lines-per-frame 312
  :vdisp-lines 280
  :vdisp-start 22
  :frame-hz 50
  :slave-id #x45)
