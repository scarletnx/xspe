;;;; sms1.lisp - Sega Master System 1 (Export) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Export Sega Master System (Model 1): 315-5124 VDP (NTSC 262 lines), port
;;;; 3Fh TH/TR region loopback, no built-in YM2413 FM unit [MAME sms.cpp].

(in-package :sys.sms)

(defmodel sms1 :family sms :role :machine
  :doc "Sega Master System 1 (Export): 315-5124 VDP, NTSC"
  :lines 262
  :pal 0
  :export 1
  :features (:ntsc :export :vdp-5124))
