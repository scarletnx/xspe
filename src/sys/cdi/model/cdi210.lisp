;;;; cdi210.lisp - Philips CD-i 210 (Mono-II/III PAL) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (src/mame/philips/cdi.cpp, cdi210):
;;;; SCC68070 at 15.5 MHz, 1 MiB main/video RAM (2 x 512 KiB), 512 KiB System
;;;; ROM, 8 KiB MK48T08 NVRAM, PAL 50 Hz display (312 scanlines), optional DVC.
;;;; Model-specific timing constants *(unverified)*.

(in-package :sys.cdi)

(defmodel cdi210 :family cdi :role :machine
  :doc "Philips CD-i 210 (Mono-II/III): SCC68070 15.5 MHz, 1 MiB RAM, PAL 50 Hz, MCD212 + CDIC + SLAVE"
  :features (:pal :mono2 :dvc-slot)
  :cpu-hz 15500000
  :ram-banks 2
  :rom-size #x00080000
  :lines-per-frame 312
  :vdisp-lines 280
  :vdisp-start 22
  :frame-hz 50
  :slave-id #x21)
