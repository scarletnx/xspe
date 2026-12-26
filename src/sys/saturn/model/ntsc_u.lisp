;;;; ntsc_u.lisp - Sega Saturn (NTSC-U, North America) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; North American Sega Saturn: dual SH-2 at 28.63636 MHz, NTSC 262 lines,
;;;; SMPC area code 4 (North America) [MAME src/mame/sega/saturn.cpp].

(in-package :sys.saturn)

(defmodel ntsc-u :family saturnhw :role :machine
  :doc "Sega Saturn (NTSC-U, North America): dual SH-2, SMPC area code 4"
  :area-code #x04
  :lines 262
  :features (:ntsc :north-america))
