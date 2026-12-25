;;;; pal.lisp - NES-PAL hardware revision model (RP2A07 + RP2C07).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; European / Australian PAL NES: 26.601712 MHz master clock, RP2A07 CPU/APU
;;;; (/16), RP2C07 PPU (/5, 312 scanlines, no odd-frame dot skip, swapped R/G
;;;; colour emphasis bits) [NESDEV "Clock rate"; MAME src/mame/nintendo/nes.cpp].

(in-package :sys.nes)

(defmodel pal :family nes :role :machine
  :doc "Nintendo Entertainment System (NES-PAL): RP2A07 + RP2C07"
  :tv 2
  :master-hz 26601712
  :cpu-div 16
  :dot-div 5
  :scanlines 312
  :features (:pal :swapped-emphasis))
