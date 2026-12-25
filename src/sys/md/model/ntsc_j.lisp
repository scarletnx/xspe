;;;; ntsc_j.lisp - Sega Mega Drive Model 1 (NTSC-J, Japan) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Japanese Mega Drive (NTSC, domestic): 53.693175 MHz master clock, 262
;;;; scanlines, I/O version register bits 7=0 (domestic), 6=0 (NTSC)
;;;; [GENSOFT "System", "I/O"; MAME src/mame/sega/megadriv.cpp].

(in-package :sys.md)

(defmodel ntsc-j :family md :role :machine
  :doc "Sega Mega Drive (NTSC-J, Japan): 53.693175 MHz, 262 lines"
  :region-idx 3
  :pal 0
  :overseas 0
  :master-hz 53693175
  :lines 262
  :features (:ntsc :japan))
