;;;; intv-ecs.lisp - Mattel Intellivision + Entertainment Computer System (ECS) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intellivision Master Component with ECS add-on ([MAME] intv.cpp, [INTV-TECH]):
;;;; adds 2 KiB 8-bit ECS RAM (4000h-47FFh mirrored to 4FFFh), second AY-3-8914 PSG
;;;; at 00F0h-00FFh, and 12 KiW banked ECS ROM (pages 2000h, 7000h, E000h).

(in-package :sys.intv)

(defmodel intv-ecs :family intv :role :machine
  :doc "Mattel Intellivision + ECS (NTSC, 2 KiB ECS RAM, dual AY-3-8914, banked ECS ROM)"
  :features (:ntsc :ecs)
  :cpu-hz 894886
  :cycles-per-line 57
  :lines-per-frame 262
  :vblank-line 192
  :vblank-irq-lines 66)
