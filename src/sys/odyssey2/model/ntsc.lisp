;;;; ntsc.lisp - Magnavox Odyssey 2 (Intel 8244, NTSC) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Magnavox Odyssey 2 (NTSC): Intel 8048 + Intel 8244 VDC (262 lines),
;;;; optional The Voice (SP0256-019) add-on [MAME src/mame/philips/odyssey2.cpp].

(in-package :sys.odyssey2)

(defmodel ntsc :family odyssey2 :role :machine
  :doc "Magnavox Odyssey 2 (NTSC): Intel 8048 + Intel 8244 VDC, 262 lines"
  :lines 262
  :features (:ntsc :i8244 :the-voice))
