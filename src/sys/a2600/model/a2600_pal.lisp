;;;; a2600_pal.lisp - Atari 2600 PAL machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 2600 PAL: 3.546894 MHz colour clock (1.182298 MHz 6507), 228 colour
;;;; clocks/line, 312 lines/frame, 160x264 visible window, PAL TIA palette
;;;; ([VCSFACTS] region.md, [2K6SPECS], [MAME] a2600.cpp).

(in-package :sys.a2600)

(defmodel a2600-pal :family a2600hw :role :machine
  :doc "Atari 2600 PAL (3.546894 MHz colour clock, 312 lines, 50 Hz)"
  :features (:pal)
  :region 2
  :win-first 27
  :win-height 264)
