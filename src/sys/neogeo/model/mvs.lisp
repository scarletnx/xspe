;;;; mvs.lisp - SNK Neo Geo MVS (Multi Video System arcade) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SNK Neo Geo MVS arcade board: 12 MHz 68000, 4 MHz Z80, LSPC2, YM2610,
;;;; 64 KiB battery Backup RAM, DIP switches, coin/service inputs, uPD4990A
;;;; calendar RTC, STATUS_B bit 7 = 1 [MAME src/mame/neogeo/neogeo.cpp].

(in-package :sys.neogeo)

(defmodel mvs :family neogeo :role :machine
  :doc "SNK Neo Geo MVS (Arcade): 68000 + Z80 + LSPC2 + YM2610, 64 KiB SRAM, uPD4990A RTC"
  :aes 0
  :features (:mvs :backup-ram :dipsw :rtc-4990a :cartridge))
