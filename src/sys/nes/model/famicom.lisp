;;;; famicom.lisp - Family Computer (HVC-001, NTSC-J) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Japanese HVC-001 Famicom: 21.477272 MHz NTSC master clock, RP2A03 + RP2C02
;;;; (262 scanlines, odd-frame dot skip), hardwired controllers whose shift
;;;; registers read 0 past bit 7 and $4016 driving bits 0-2 only (bit 0 player 1,
;;;; bit 1 expansion, bit 2 player 2 mic) [NESDEV "Standard controller"; MAME
;;;; src/mame/nintendo/nes.cpp, src/devices/bus/nes_ctrl/joypad.cpp] *(unverified)*.

(in-package :sys.nes)

(defmodel famicom :family nes :role :machine
  :doc "Family Computer (HVC-001, NTSC-J): RP2A03 + RP2C02, hardwired pads"
  :tv 1
  :master-hz 21477272
  :cpu-div 12
  :dot-div 4
  :scanlines 262
  :features (:ntsc :odd-frame-skip :famicom-pad))
