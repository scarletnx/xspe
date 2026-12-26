;;;; coleco-ntsc.lisp - ColecoVision NTSC (TMS9928A, 3.579545 MHz) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Standard North American NTSC ColecoVision ([MAME] coleco.cpp, [TMS9918A-DM]):
;;;; Z80 at 3.579545 MHz, 228 T-states/line, 262 scanlines/frame (~59.92 Hz),
;;;; TMS9928A VDP (192 visible lines, VBlank NMI at line 192), SN76489 PSG.

(in-package :sys.coleco)

(defmodel coleco-ntsc :family coleco :role :machine
  :doc "ColecoVision NTSC (3.579545 MHz Z80, TMS9928A, 262 scanlines, 59.92 Hz)"
  :features (:ntsc)
  :cpu-hz 3579545
  :cycles-per-line 228
  :lines-per-frame 262
  :vblank-line 192)
