;;;; pal.lisp - Leisure Vision / MPT-03 (PAL Arcadia 2001) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PAL Arcadia 2001 / MPT-03 / Schmid TVG 2000: Signetics 2650 + 2637 UVI
;;;; (312 lines, 50 Hz) [MAME src/mame/emerson/arcadia.cpp].

(in-package :sys.arcadia)

(defmodel pal :family arcadia :role :machine
  :doc "Arcadia 2001 / MPT-03 (PAL): Signetics 2650 + 2637 UVI, 312 lines"
  :lines 312
  :features (:pal :mpt03))
