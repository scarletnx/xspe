;;;; pippin-atmark.lisp - Apple Bandai Pippin Atmark (Japanese NTSC) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (src/mame/apple/pippin.cpp, pippin):
;;;; PowerPC 603 at 66 MHz, 6 MiB RAM (5 MiB system + 1 MiB video/expansion),
;;;; 4 MiB Mac/Pippin Boot ROM at FFC00000h, 128 KiB NVRAM, TAOS ASIC, 4x CD-ROM,
;;;; AppleJack P-ADB, GeoPort Z8530 SCC, AWACS stereo audio, NTSC 60 Hz.
;;;; Model-specific ID bits *(unverified)*.

(in-package :sys.pippin)

(defmodel pippin-atmark :family pippin :role :machine
  :doc "Apple Bandai Pippin Atmark (NTSC): PPC603 66 MHz, 6 MiB RAM, 4 MiB ROM, TAOS ASIC"
  :features (:ntsc :atmark :pci-slot)
  :pvr #x00030201
  :cpu-hz 66000000
  :tb-hz 16500000
  :ram-size #x00600000
  :rom-size #x00400000
  :lines-per-frame 262
  :frame-hz 60
  :board-id #x00010001)
