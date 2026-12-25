;;;; a800_ntsc.lisp - Atari 800 NTSC machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 800 NTSC: MOS 6502 / SALLY 6502C at 1.7897725 MHz, 114 cycles/line,
;;;; 262 scanlines/frame (59.92 Hz), GTIA NTSC palette and PAL register 0Fh
;;;; ([ATARI-HM], [MAME] atari400.cpp).

(in-package :sys.atari800)

(defmodel a800-ntsc :family atari800hw :role :machine
  :doc "Atari 800 NTSC (1.7897725 MHz, 262 lines, 60 Hz, NTSC GTIA)"
  :features (:ntsc)
  :cpu-hz 1789773
  :lines-per-frame 262
  :pal-reg #x0F)
