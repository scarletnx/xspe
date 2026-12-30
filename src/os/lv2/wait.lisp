;;;; wait.lisp - what a wait that watches a word costs on the PS3's PPE, and how often its loop reads the clock.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; mftb takes 45 cycles or more, as long as twenty simple instructions, and the core's other hardware thread waits
;;;; with it: work beside a thread that reads the clock at every look took 9.4 times as long as beside an idle one.
;;;; So the loop (tools/ctil/resolute/common/waitword.h) reads it once in so many looks, and lv2nums.h has their
;;;; number (tools/lv2/lv2nums.lisp). A wait ends late by that many looks and one read of the clock at most.

(in-package :os.lv2)

(export '(ppe-wait-looks ppe-line-spins))

(defparameter *ppe-wait-cycles*
  (list :look (getf isa.ppc.wait:*cell-ppe-wait-cycles* :look)
        :look-idle (getf isa.ppc.wait:*cell-ppe-wait-cycles* :look-idle)
        :clock (getf isa.ppc.wait:*cell-ppe-wait-cycles* :clock))
  "cycles of 3.2 GHz, medians of three runs on a console with the core's other hardware thread at work (2026-12-29,
#5628), sourced from ISA.PPC.WAIT:*CELL-PPE-WAIT-CYCLES*. :LOOK is the word read and compared, then the pause, four
or 31,31,31 (:LOOK-IDLE with the other thread idle); :CLOCK is mftb")

(defparameter *ppe-clock-share* isa.ppc.wait:*cell-ppe-clock-share*
  "a read of the clock may take one part in so many of its looks' time, sourced from ISA.PPC.WAIT:*CELL-PPE-CLOCK-SHARE*.
Work beside the wait took 1.28 times as long as beside an idle thread with 16, 1.46 with 8 and 1.37 with 32 (the same runs)")

(defun ppe-wait-looks ()
  "the looks between two reads of the clock"
  (values (isa.ppc.wait:cell-ppe-wait-looks)))

(defun ppe-line-spins ()
  "spin iterations before yielding a 128-byte line-stripe lock on Cell PPE"
  (values (isa.ppc.wait:cell-ppe-line-spins)))
