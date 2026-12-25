;;;; sc3000.lisp - Sega SC-3000 home computer (2 KiB Work RAM, keyboard matrix) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sega SC-3000: 2 KiB Work RAM mirrored across C000h-FFFFh, i8255 Port C bits
;;;; 0-2 select the 7-row keyboard matrix (row 7 selects joysticks) read on Ports A/B
;;;; [MAME src/mame/sega/sg1000.cpp].

(in-package :sys.sg1000)

(defmodel sc3000 :family sg1000 :role :machine
  :doc "Sega SC-3000: 2 KiB RAM, TMS9918A, SN76489, i8255 keyboard matrix"
  :ram-mirror #x800
  :features (:ntsc :sc3000 :keyboard))
