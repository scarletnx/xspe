;;;; md_nomad.lisp - Sega Genesis Nomad (MK-6100, NTSC-U handheld) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sega Genesis Nomad (1995): portable Genesis built on the Sega 315-5660 /
;;;; 315-5700 integrated ASIC (NTSC-U 53.693175 MHz, 262 lines, export region),
;;;; built-in 6-button controller wired to Port 1 (Port 2 external), built-in
;;;; 3.25" backlit passive-matrix colour LCD (320x224), no Sega CD expansion
;;;; slot (version register bit 5 = 1), composite AV out
;;;; [MAME src/mame/sega/megadriv.cpp, src/mame/sega/megadriv_rad.cpp] *(unverified)*.

(in-package :sys.md)

(defmodel md-nomad :family md :role :machine
  :doc "Sega Genesis Nomad (MK-6100): portable NTSC-U Genesis, built-in 6-button pad & LCD"
  :region-idx 1
  :pal 0
  :overseas 1
  :master-hz 53693175
  :lines 262
  :features (:ntsc :overseas :handheld :builtin-6btn :no-expansion))
