;;;; ntsc.lisp - Atari Jaguar (NTSC) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NTSC Atari Jaguar: 26.590906 MHz system clock (68000 at 13.295 MHz),
;;;; 262 scanlines, JOYBUTS bit 4 = 1 (NTSC) [JAG-SRM; MAME src/mame/atari/jaguar.cpp].

(in-package :sys.jaguar)

(defmodel ntsc :family jaguar :role :machine
  :doc "Atari Jaguar (NTSC): 68000 + Tom + Jerry, 262 lines, JOYBUTS NTSC=1"
  :ntsc-bit #x0010
  :lines 262
  :features (:ntsc))
