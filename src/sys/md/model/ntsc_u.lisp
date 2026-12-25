;;;; ntsc_u.lisp - Sega Genesis Model 1 (NTSC-U, Export) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; North American Genesis (NTSC, export): 53.693175 MHz master clock, 262
;;;; scanlines, I/O version register bits 7=1 (export), 6=0 (NTSC)
;;;; [GENSOFT "System", "I/O"; MAME src/mame/sega/megadriv.cpp].

(in-package :sys.md)

(defmodel ntsc-u :family md :role :machine
  :doc "Sega Genesis (NTSC-U, Export): 53.693175 MHz, 262 lines"
  :region-idx 1
  :pal 0
  :overseas 1
  :master-hz 53693175
  :lines 262
  :features (:ntsc :overseas))
