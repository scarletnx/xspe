;;;; mark3.lisp - Sega Mark III (Japan) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Japanese Sega Mark III: 315-5124 VDP (NTSC 262 lines), YM2413 FM Sound
;;;; Unit attachment (ports F0h/F1h/F2h), Japanese region (port 3Fh TH/TR
;;;; loopback absent on domestic Mark III) [MAME src/mame/sega/sms.cpp].

(in-package :sys.sms)

(defmodel mark3 :family sms :role :machine
  :doc "Sega Mark III (Japan): 315-5124 VDP, YM2413 FM unit, NTSC"
  :lines 262
  :pal 0
  :export 0
  :features (:ntsc :fm-unit :vdp-5124))
