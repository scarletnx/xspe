;;;; ntsc.lisp - NES-001 NTSC hardware revision model (RP2A03G + RP2C02G).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; North American / NTSC front-loading NES-001: 21.477272 MHz master clock,
;;;; RP2A03G CPU/APU (/12), RP2C02G PPU (/4, 262 scanlines, odd-frame dot skip),
;;;; detachable controller ports (shift register reads 1 past bit 7)
;;;; [NESDEV "Clock rate", "Standard controller"; MAME src/mame/nintendo/nes.cpp].

(in-package :sys.nes)

(defmodel ntsc :family nes :role :machine
  :doc "Nintendo Entertainment System (NES-001, NTSC): RP2A03G + RP2C02G"
  :tv 1
  :master-hz 21477272
  :cpu-div 12
  :dot-div 4
  :scanlines 262
  :features (:ntsc :odd-frame-skip))
