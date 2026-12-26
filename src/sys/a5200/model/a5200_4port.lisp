;;;; a5200_4port.lisp - Atari 5200 4-port SuperSystem machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 5200 4-port (1982, Rev A BIOS): SALLY 6502C at 1.7897725 MHz, 16 KiB RAM,
;;;; 4 analog joystick/keypad ports (POT0..POT7, TRIG0..TRIG3) ([A5200-HM], [MAME] a5200.cpp).

(in-package :sys.a5200)

(defmodel a5200-4port :family a5200hw :role :machine
  :doc "Atari 5200 4-port SuperSystem (1.79 MHz NTSC, 4 analog/keypad ports)"
  :features (:ntsc :four-port)
  :ports 4
  :cpu-hz 1789773
  :lines-per-frame 262)
