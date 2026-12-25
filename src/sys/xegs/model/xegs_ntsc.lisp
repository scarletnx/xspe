;;;; xegs_ntsc.lisp - Atari XEGS NTSC machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari XEGS NTSC (1987): SALLY 6502C at 1.7897725 MHz, 114 cycles/line,
;;;; 262 scanlines/frame (59.92 Hz), GTIA NTSC palette and PAL register 0Fh
;;;; ([ATARI-XEGS], [MAME] atari400.cpp).

(in-package :sys.xegs)

(defmodel xegs-ntsc :family xegshw :role :machine
  :doc "Atari XEGS NTSC (1.7897725 MHz, 262 lines, 60 Hz)"
  :features (:ntsc)
  :cpu-hz 1789773
  :lines-per-frame 262
  :pal-reg #x0F)
