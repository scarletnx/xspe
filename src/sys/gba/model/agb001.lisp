;;;; agb001.lisp - Nintendo Game Boy Advance (AGB-001) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Original Nintendo Game Boy Advance (AGB-001): ARM7TDMI at 16.777216 MHz,
;;;; reflective TFT 240x160 LCD (no backlight), 256 KiB EWRAM, 32 KiB IWRAM,
;;;; 96 KiB VRAM [GBATEK; MAME src/mame/nintendo/gba.cpp].

(in-package :sys.gba)

(defmodel agb001 :family gba :role :machine
  :doc "Nintendo Game Boy Advance (AGB-001): ARM7TDMI 16.78 MHz, reflective LCD"
  :clock-hz 16777216
  :features (:agb001 :reflective-lcd))
