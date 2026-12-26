;;;; sms_gg.lisp - Sega Game Gear (315-5378 VDP) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sega Game Gear handheld: Z80 at 3.579545 MHz, Sega 315-5378 VDP with
;;;; 64-byte 12-bit BGR444 CRAM (even/odd byte latch), 160x144 LCD viewport
;;;; cropped from 256x192 (X=48..207, Y=24..167), Game Gear system I/O ports
;;;; 00h-06h (Start button bit 7 of 00h, EXT serial/parallel 01h-05h, stereo
;;;; PSG channel panning mask 06h) [MAME src/mame/sega/sms.cpp, 315_5124.cpp].

(in-package :sys.sms)

(defmodel sms-gg :family sms :role :machine
  :doc "Sega Game Gear: 315-5378 VDP (12-bit CRAM, 160x144 viewport), stereo PSG, I/O 00h-06h"
  :lines 262
  :pal 0
  :export 1
  :view-x 48
  :view-y 24
  :view-w 160
  :view-h 144
  :features (:ntsc :export :game-gear :stereo-psg :vdp-5378))
