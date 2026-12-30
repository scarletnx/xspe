;;;; wait.lisp - real-silicon Cell PPE wait, timebase, and SMT sibling-slowdown facts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Single source of truth shared by:
;;;;   - src/isa/ppc/cost.lisp  (CELL-PPU :timestamp, :pause, and SMT wait properties)
;;;;   - src/os/lv2/wait.lisp   (OS.LV2:PPE-WAIT-LOOKS and OS.LV2:PPE-LINE-SPINS for lv2nums.h)
;;;;
;;;; Depends on Common Lisp (:cl) alone so standalone build-time generators
;;;; (tools/lv2/lv2prog.cmake xspe_lv2_nums) can load it without CORE or ISA.PPC.

(defpackage :isa.ppc.wait
  (:use :cl)
  (:export #:*cell-ppe-clock-mhz*
           #:*cell-ppe-syscall-cycles*
           #:*cell-ppe-wait-cycles*
           #:*cell-ppe-clock-share*
           #:*cell-ppe-smt-wait-slowdown*
           #:cell-ppe-wait-looks
           #:cell-ppe-line-spins))

(in-package :isa.ppc.wait)

(defparameter *cell-ppe-clock-mhz* 3200
  "Cell Broadband Engine PPE core clock frequency in MHz.")

(defparameter *cell-ppe-syscall-cycles* 1600
  "Estimated Cell PPE LV2 syscall round-trip latency in 3.2 GHz cycles (500 ns).")

(defparameter *cell-ppe-wait-cycles* '(:look 54 :look-idle 23 :clock 48)
  "Cycles of 3.2 GHz, medians of three runs on a console with the core's other hardware thread at work
(2026-12-29, #5628). :LOOK is a word read and compare plus four or 31,31,31 pauses; :LOOK-IDLE is the
same with the sibling hardware thread idle; :CLOCK is mftb (timebase read).")

(defparameter *cell-ppe-clock-share* 16
  "A read of the clock may take one part in so many of its looks' time. Work beside the wait took 1.28
times as long as beside an idle thread with 16, 1.46 with 8 and 1.37 with 32 (the same console runs).")

(defparameter *cell-ppe-smt-wait-slowdown*
  '(:per-look-milli 9400 :share-8-milli 1460 :share-16-milli 1280 :share-32-milli 1370)
  "Measured SMT sibling-thread slowdown in thousandths (milli) beside a PPE wait loop on real silicon:
9.4x reading mftb at every look, vs 1.46x / 1.28x / 1.37x with clock share 8 / 16 / 32.")

(defun cell-ppe-wait-looks ()
  "The looks between two reads of the timebase clock on Cell PPE."
  (ceiling (* *cell-ppe-clock-share* (getf *cell-ppe-wait-cycles* :clock))
           (getf *cell-ppe-wait-cycles* :look)))

(defun cell-ppe-line-spins ()
  "Spin iterations before yielding a 128-byte line-stripe lock on Cell PPE:
cover two LV2 syscall round-trips (3200 cycles = 1000 ns at 3.2 GHz) of 54-cycle looks
before paying a sys_timer_usleep yield."
  (ceiling (* 2 *cell-ppe-syscall-cycles*) (getf *cell-ppe-wait-cycles* :look)))
