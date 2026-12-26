;;;; intv-pal.lisp - Mattel Intellivision PAL (European 50 Hz) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; European PAL Mattel Intellivision ([MAME] intv.cpp, [INTV-TECH]):
;;;; CP1610 at 1.000 MHz (4.0 MHz / 4), 312 scanlines/frame (~50.08 Hz),
;;;; AY-3-8914 PSG at 2.0 MHz.

(in-package :sys.intv)

(defmodel intv-pal :family intv :role :machine
  :doc "Mattel Intellivision PAL (50 Hz, 1.0 MHz CP1610, 312 scanlines)"
  :features (:pal)
  :cpu-hz 1000000
  :cycles-per-line 64
  :lines-per-frame 312
  :vblank-line 192
  :vblank-irq-lines 70)
