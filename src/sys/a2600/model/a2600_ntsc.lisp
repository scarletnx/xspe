;;;; a2600_ntsc.lisp - Atari 2600 NTSC machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 2600 NTSC: 3.579545 MHz colour clock (1.193182 MHz 6507), 228 colour
;;;; clocks/line, 262 lines/frame, 160x228 visible window, NTSC TIA palette
;;;; ([SPG], [VCSFACTS] region.md, [MAME] a2600.cpp).

(in-package :sys.a2600)

(defmodel a2600-ntsc :family a2600hw :role :machine
  :doc "Atari 2600 NTSC (3.579545 MHz colour clock, 262 lines, 60 Hz)"
  :features (:ntsc)
  :region 1
  :win-first 19
  :win-height 228)
