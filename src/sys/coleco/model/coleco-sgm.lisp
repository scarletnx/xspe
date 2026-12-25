;;;; coleco-sgm.lisp - ColecoVision NTSC + Opcode Super Game Module (SGM) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ColecoVision NTSC with Opcode Super Game Module ([MAME] coleco.cpp):
;;;; adds 32 KiB expansion RAM (0000h-7FFFh via ports 53h & 7Fh BIOS swap)
;;;; and General Instrument AY-3-8910 PSG (ports 50h/51h/52h at 1.789773 MHz).

(in-package :sys.coleco)

(defmodel coleco-sgm :family coleco :role :machine
  :doc "ColecoVision NTSC + Super Game Module (32 KiB SGM RAM, AY-3-8910 PSG)"
  :features (:ntsc :sgm)
  :cpu-hz 3579545
  :cycles-per-line 228
  :lines-per-frame 262
  :vblank-line 192)
