;;;; intv.lisp - Mattel Intellivision Master Component (Model 2609, NTSC) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Original 1979 Mattel Intellivision Master Component ([MAME] intv.cpp, [INTV-TECH]):
;;;; CP1610 at 894.886 kHz (3.579545 MHz / 4), 262 scanlines/frame (~59.92 Hz),
;;;; STIC AY-3-8900, AY-3-8914 PSG at 1.789773 MHz, 4 KiW EXEC, 2 KiB GROM, 512 B GRAM.

(in-package :sys.intv)

(defmodel intv :family intv :role :machine
  :doc "Mattel Intellivision Master Component (Model 2609, NTSC, 894.886 kHz)"
  :features (:ntsc)
  :cpu-hz 894886
  :cycles-per-line 57
  :lines-per-frame 262
  :vblank-line 192
  :vblank-irq-lines 66)
