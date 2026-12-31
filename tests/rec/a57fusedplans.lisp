;;;; a57fusedplans.lisp - rec_a57_fused's plans: those of the instructions its programs have (as a57plans.lisp's).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("FMADD-FLOAT" "FMSUB-FLOAT" "FNMADD-FLOAT" "FNMSUB-FLOAT" "FMLA-ADVSIMD-VEC" "FMLS-ADVSIMD-ELT"
                         "FRECPS-ADVSIMD" "FRSQRTS-ADVSIMD" "B-UNCOND")))
        (what "a64 (a57) -> x86-64, rec_a57_fused's instructions"))
    (run-sharded-plans
     (list (list :key "a57x86" :what what :isa 'isa.a64::a64 :parts 4 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
