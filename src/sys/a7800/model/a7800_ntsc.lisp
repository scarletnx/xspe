;;;; a7800_ntsc.lisp - Atari 7800 NTSC ProSystem machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 7800 NTSC: 7.15909 MHz MARIA master clock, SALLY 6502C at 1.79 MHz fast /
;;;; 1.19 MHz slow, 454 master clocks/line, 262 scanlines/frame (visible lines 16..255),
;;;; 4 KiB NTSC BIOS ([A7800-SG], [MAME] a7800.cpp).

(in-package :sys.a7800)

(defmodel a7800-ntsc :family a7800hw :role :machine
  :doc "Atari 7800 NTSC ProSystem (7.16 MHz master, 262 lines, 60 Hz)"
  :features (:ntsc)
  :master-hz 7159090
  :lines-per-frame 262
  :vblank-end 16
  :vblank-start 256)
