;;;; ntsc_j.lisp - Sega Saturn (NTSC-J, Japan) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Japanese Sega Saturn: dual SH-2 at 28.63636 MHz, NTSC 262 lines,
;;;; SMPC area code 1 (Japan) [MAME src/mame/sega/saturn.cpp].

(in-package :sys.saturn)

(defmodel ntsc-j :family saturnhw :role :machine
  :doc "Sega Saturn (NTSC-J, Japan): dual SH-2, SMPC area code 1"
  :area-code #x01
  :lines 262
  :features (:ntsc :japan))
