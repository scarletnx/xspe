;;;; wait.lisp - what a wait that watches a word costs on the PS3's PPE, and how often its loop reads the clock.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; mftb takes 45 cycles or more, as long as twenty simple instructions, and the core's other hardware thread waits
;;;; with it: work beside a thread that reads the clock at every look took 9.4 times as long as beside an idle one.
;;;; So the loop (tools/ctil/resolute/common/waitword.h) reads it once in so many looks, and lv2nums.h has their
;;;; number (tools/lv2/lv2nums.lisp). A wait ends late by that many looks and one read of the clock at most.

(in-package :os.lv2)

(export 'ppe-wait-looks)

(defparameter *ppe-wait-cycles* '(:look 54 :clock 48)
  "cycles of 3.2 GHz, medians of three runs on a console with the core's other hardware thread at work (2026-12-29,
#5628). :LOOK is the word read and compared, then the pause, four or 31,31,31 (23 with the other thread idle); :CLOCK
is mftb")

(defparameter *ppe-clock-share* 16
  "a read of the clock may take one part in so many of its looks' time. Work beside the wait took 1.28 times as long as
beside an idle thread with 16, 1.46 with 8 and 1.37 with 32 (the same runs)")

(defun ppe-wait-looks ()
  "the looks between two reads of the clock"
  (values (ceiling (* *ppe-clock-share* (getf *ppe-wait-cycles* :clock)) (getf *ppe-wait-cycles* :look))))
