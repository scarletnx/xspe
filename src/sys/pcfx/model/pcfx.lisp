;;;; pcfx.lisp - NEC PC-FX (FX-NTSC) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NEC PC-FX (1994): NEC V810 (uPD70732) at 21.47727 MHz, 2 MiB Main RAM,
;;;; 1 MiB BIOS ROM, 32 KiB Internal Backup RAM, dual HuC6270 VDCs, HuC6261
;;;; VCE (YUV844), HuC6272 KING (512 KiB KRAM, SCSI, BG0-3, ADPCM), HuC6271
;;;; RAINBOW (FX-GA/JPEG), HuC6230 SoundBox [MAME src/mame/nec/pcfx.cpp].

(in-package :sys.pcfx)

(defmodel pcfx :family pcfx :role :machine
  :doc "NEC PC-FX: V810, dual HuC6270, HuC6261 VCE, HuC6272 KING, HuC6271 RAINBOW, HuC6230 SoundBox"
  :cpu-hz 21477272
  :lines 262
  :features (:ntsc :dual-vdc :king :rainbow :soundbox))
