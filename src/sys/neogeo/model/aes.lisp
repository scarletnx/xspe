;;;; aes.lisp - SNK Neo Geo AES (Advanced Entertainment System home) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SNK Neo Geo AES home console: 12 MHz 68000, 4 MHz Z80, LSPC2, YM2610,
;;;; memory card slot, STATUS_B bit 7 = 0, no MVS backup RAM or uPD4990A RTC
;;;; [MAME src/mame/neogeo/neogeo.cpp].

(in-package :sys.neogeo)

(defmodel aes :family neogeo :role :machine
  :doc "SNK Neo Geo AES (Home): 68000 + Z80 + LSPC2 + YM2610, memory card"
  :aes 1
  :features (:aes :cartridge))
