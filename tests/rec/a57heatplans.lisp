;;;; a57heatplans.lisp - rec_a57_heat's plans: those of the instructions its program has (as a57plans.lisp's).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("MOVZ-64" "ADD-ADDSUB-IMM-64" "SUB-ADDSUB-IMM-64" "BL" "RET" "CBNZ-64" "B-UNCOND")))
        (what "a64 (a57) -> x86-64, rec_a57_heat's instructions"))
    (run-sharded-plans
     (list (list :key "a57x86" :what what :isa 'isa.a64::a64 :parts 1 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
