;;;; gamecom.lisp - Tiger Game.com hardware model (SM8521, 200x160 4-shade LCD, dual slots).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tiger Game.com (1997): Sharp SM8521 at 5.5296 MHz, 200x160 4-shade STN LCD,
;;;; 13x10 resistive touchscreen grid, dual cartridge slots, 4-ch sound [MAME gamecom.cpp].

(in-package :sys.gamecom)

(defmodel gamecom :family gamecom :role :machine
  :doc "Tiger Game.com: Sharp SM8521, 200x160 4-shade LCD, dual cart slots, touchscreen [MAME]"
  :clock-hz 5529600
  :width 200
  :height 160
  :features (:touchscreen :dual-slot))
