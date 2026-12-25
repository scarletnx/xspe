;;;; ntsc.lisp - Emerson Arcadia 2001 (NTSC) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Emerson Arcadia 2001 (NTSC): Signetics 2650 at 894.9 kHz, Signetics 2637
;;;; UVI (262 lines, 60 Hz) [MAME src/mame/emerson/arcadia.cpp].

(in-package :sys.arcadia)

(defmodel ntsc :family arcadia :role :machine
  :doc "Emerson Arcadia 2001 (NTSC): Signetics 2650 + 2637 UVI, 262 lines"
  :lines 262
  :features (:ntsc :arcadia2001))
