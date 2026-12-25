;;;; intv2.lisp - Mattel Intellivision II (Model 5872, NTSC) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 1983 Mattel Intellivision II ([MAME] intv.cpp, [INTV-TECH]):
;;;; NTSC 894.886 kHz CP1610, adds 256-word EXEC2 extension ROM at 0400h-04FFh.

(in-package :sys.intv)

(defmodel intv2 :family intv :role :machine
  :doc "Mattel Intellivision II (Model 5872, NTSC, 894.886 kHz, EXEC2 0400h-04FFh)"
  :features (:ntsc :intv2)
  :cpu-hz 894886
  :cycles-per-line 57
  :lines-per-frame 262
  :vblank-line 192
  :vblank-irq-lines 66)
