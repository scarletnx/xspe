;;;; a800_pal.lisp - Atari 800 PAL machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 800 PAL: MOS 6502 / SALLY 6502C at 1.773447 MHz, 114 cycles/line,
;;;; 312 scanlines/frame (49.86 Hz), GTIA PAL palette and PAL register 01h
;;;; ([ATARI-HM], [MAME] atari400.cpp).

(in-package :sys.atari800)

(defmodel a800-pal :family atari800hw :role :machine
  :doc "Atari 800 PAL (1.773447 MHz, 312 lines, 50 Hz, PAL GTIA)"
  :features (:pal)
  :cpu-hz 1773447
  :lines-per-frame 312
  :pal-reg #x01)
