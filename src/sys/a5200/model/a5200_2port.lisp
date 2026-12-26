;;;; a5200_2port.lisp - Atari 5200 2-port SuperSystem machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari 5200 2-port (1983, Rev B BIOS): SALLY 6502C at 1.7897725 MHz, 16 KiB RAM,
;;;; 2 analog joystick/keypad ports (ports 2..3 unconnected) ([A5200-HM], [MAME] a5200.cpp).

(in-package :sys.a5200)

(defmodel a5200-2port :family a5200hw :role :machine
  :doc "Atari 5200 2-port SuperSystem (1.79 MHz NTSC, 2 analog/keypad ports)"
  :features (:ntsc :two-port)
  :ports 2
  :cpu-hz 1789773
  :lines-per-frame 262)
