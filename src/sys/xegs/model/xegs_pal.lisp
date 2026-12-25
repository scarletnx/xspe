;;;; xegs_pal.lisp - Atari XEGS PAL machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari XEGS PAL (1987): SALLY 6502C at 1.773447 MHz, 114 cycles/line,
;;;; 312 scanlines/frame (49.86 Hz), GTIA PAL palette and PAL register 01h
;;;; ([ATARI-XEGS], [MAME] atari400.cpp).

(in-package :sys.xegs)

(defmodel xegs-pal :family xegshw :role :machine
  :doc "Atari XEGS PAL (1.773447 MHz, 312 lines, 50 Hz)"
  :features (:pal)
  :cpu-hz 1773447
  :lines-per-frame 312
  :pal-reg #x01)
