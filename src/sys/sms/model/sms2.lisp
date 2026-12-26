;;;; sms2.lisp - Sega Master System 2 (315-5246 VDP) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sega Master System II: 315-5246 VDP (adds 224/240-line Mode 4 height
;;;; selection in R0/R1, fixes SMS1 sprite zoom quirks), port 3Fh TH/TR
;;;; region loopback [MAME src/mame/sega/sms.cpp, 315_5124.cpp].

(in-package :sys.sms)

(defmodel sms2 :family sms :role :machine
  :doc "Sega Master System 2 (Export): 315-5246 VDP, NTSC"
  :lines 262
  :pal 0
  :export 1
  :features (:ntsc :export :vdp-5246))
