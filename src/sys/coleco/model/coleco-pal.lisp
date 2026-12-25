;;;; coleco-pal.lisp - ColecoVision PAL (TMS9929A, 3.546895 MHz, 50 Hz) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; European PAL ColecoVision ([MAME] coleco.cpp, [TMS9918A-DM]):
;;;; Z80 at 3.546895 MHz, 228 T-states/line, 313 scanlines/frame (~49.7 Hz / 50 Hz),
;;;; TMS9929A VDP (192 visible lines, VBlank NMI at line 192), SN76489 PSG.

(in-package :sys.coleco)

(defmodel coleco-pal :family coleco :role :machine
  :doc "ColecoVision PAL (3.546895 MHz Z80, TMS9929A, 313 scanlines, 50 Hz)"
  :features (:pal)
  :cpu-hz 3546895
  :cycles-per-line 228
  :lines-per-frame 313
  :vblank-line 192)
