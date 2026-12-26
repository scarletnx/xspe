;;;; pippin-world.lisp - Apple Bandai Pippin @WORLD (US/European) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (src/mame/apple/pippin.cpp):
;;;; PowerPC 603 at 66 MHz, 6 MiB RAM, 4 MiB Boot ROM, 128 KiB NVRAM, TAOS ASIC
;;;; (NTSC/PAL switchable), 4x CD-ROM, AppleJack P-ADB, GeoPort SCC, AWACS audio.
;;;; Model-specific ID bits *(unverified)*.

(in-package :sys.pippin)

(defmodel pippin-world :family pippin :role :machine
  :doc "Apple Bandai Pippin @WORLD (US/EU): PPC603 66 MHz, 6 MiB RAM, 4 MiB ROM, TAOS ASIC"
  :features (:ntsc :pal-capable :world :pci-slot)
  :pvr #x00030201
  :cpu-hz 66000000
  :tb-hz 16500000
  :ram-size #x00600000
  :rom-size #x00400000
  :lines-per-frame 262
  :frame-hz 60
  :board-id #x00010002)
