;;;; pal.lisp - Atari Jaguar (PAL) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PAL Atari Jaguar: 26.593900 MHz system clock, 312 scanlines,
;;;; JOYBUTS bit 4 = 0 (PAL) [JAG-SRM; MAME src/mame/atari/jaguar.cpp].

(in-package :sys.jaguar)

(defmodel pal :family jaguar :role :machine
  :doc "Atari Jaguar (PAL): 68000 + Tom + Jerry, 312 lines, JOYBUTS NTSC=0"
  :ntsc-bit #x0000
  :lines 312
  :features (:pal))
