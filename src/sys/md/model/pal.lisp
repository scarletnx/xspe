;;;; pal.lisp - Sega Mega Drive (PAL, Europe/Export) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; European / Australian PAL Mega Drive: 53.203424 MHz master clock, 313
;;;; scanlines (V28/V30), I/O version register bits 7=1 (export), 6=1 (PAL)
;;;; [GENSOFT "System", "I/O"; MAME src/mame/sega/megadriv.cpp].

(in-package :sys.md)

(defmodel pal :family md :role :machine
  :doc "Sega Mega Drive (PAL, Export): 53.203424 MHz, 313 lines"
  :region-idx 2
  :pal 1
  :overseas 1
  :master-hz 53203424
  :lines 313
  :features (:pal :overseas))
