;;;; a7800_pal.lisp - Atari 7800 PAL ProSystem machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 7800 PAL: 7.09379 MHz MARIA master clock, SALLY 6502C at 1.77 MHz fast /
;;;; 1.18 MHz slow, 454 master clocks/line, 312 scanlines/frame (visible lines 34..273),
;;;; 16 KiB PAL BIOS ([A7800-SG], [MAME] a7800.cpp).

(in-package :sys.a7800)

(defmodel a7800-pal :family a7800hw :role :machine
  :doc "Atari 7800 PAL ProSystem (7.09 MHz master, 312 lines, 50 Hz)"
  :features (:pal)
  :master-hz 7093790
  :lines-per-frame 312
  :vblank-end 34
  :vblank-start 274)
