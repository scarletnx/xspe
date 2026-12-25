;;;; cd.lisp - SNK Neo Geo CD (front/top-loader) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SNK Neo Geo CD: 12 MHz 68000, 4 MHz Z80, LSPC2, YM2610 (ADPCM-B only via
;;;; 1 MiB PCM DRAM), 2 MiB 68k Program DRAM, 4 MiB Sprite DRAM, 128 KiB Fix
;;;; DRAM, 64 KiB Z80 DRAM, CD-ROM drive (FF0000h control regs)
;;;; [MAME src/mame/neogeo/neocd.cpp] *(unverified)*.

(in-package :sys.neogeo)

(defmodel cd :family neogeo :role :machine
  :doc "SNK Neo Geo CD: 68000 + Z80 + LSPC2 + YM2610, 2 MiB Prog DRAM, CD-ROM"
  :aes 1
  :features (:aes :neocd :cdrom))
