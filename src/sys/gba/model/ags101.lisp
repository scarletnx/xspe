;;;; ags101.lisp - Nintendo Game Boy Advance SP (AGS-101, backlit LCD) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Nintendo Game Boy Advance SP (AGS-101): ARM7TDMI at 16.777216 MHz,
;;;; dual-level backlit transmissive TFT 240x160 LCD [MAME src/mame/nintendo/gba.cpp].

(in-package :sys.gba)

(defmodel ags101 :family gba :role :machine
  :doc "Nintendo Game Boy Advance SP (AGS-101): ARM7TDMI 16.78 MHz, backlit LCD"
  :clock-hz 16777216
  :features (:ags101 :backlit-lcd))
