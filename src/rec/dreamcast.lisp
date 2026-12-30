;;;; dreamcast.lisp - the Dreamcast's SH-4 recompiled: the machine's facts (guest.lisp, DEFINE-REC-MACHINE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-rec-machine :sys.dreamcast isa.sh::sh4
  :step isa.sh::sh4-step :steps sys.dreamcast::dreamcast-step-block :insns sys.dreamcast::*insns*
  :clock (:one sys.dreamcast::dreamcast-step :each cpi
          :now sys.dreamcast::*now* :next-event sys.dreamcast::*next-event* :events sys.dreamcast::run-events
          :limit sys.dreamcast::*insn-limit* :waits (= (isa.sh::sh-stop cpu) 1))
  ;; a CPU that sleeps or stopped, a branch to take, a delay slot, addresses that are translated
  :pending ((/= (isa.sh::sh-stop cpu) 0) (/= (isa.sh::sh-taken cpu) 0) isa.sh::sh-slot
            (logbitp 0 (isa.sh::sh-mmucr cpu))))

;; Dreamcast runs SH-4 recompiled blocks on the main thread alone (stream units never execute
;; recompiled blocks) and does not enter SCHED-LOOP; override block.lisp's SCHED-STOP-WORLD
;; hooks so region resets do not underflow *SCHED-UNLOCKED* (same pattern as saturn.lisp / a32.lisp).
(defun rec-stop-world () nil)
(defun rec-resume-world () nil)
