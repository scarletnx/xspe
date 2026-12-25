;;;; sm8521.lisp - Sharp SM8521 MCU model (Tiger Game.com CPU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sharp SM8521: SM8500 8-bit CPU core with 1 KiB internal RAM (0000h-03FFh
;;;; including SFRs at 0000h-007Fh), 4 KiB internal mask ROM, LCD controller,
;;;; DMA bit-blitter, dual timers, and 4-channel sound [MAME sm8500.cpp, gamecom.cpp].

(in-package :isa.sm8500)

(defmodel sm8521 :family sm8500 :isa sm8500
  :doc "Sharp SM8521: SM8500 core with 1 KiB internal RAM and Game.com peripherals [MAME]"
  :clock-hz 5529600
  :iram-size 1024
  :features (:sm8521 :dm-prefix))
