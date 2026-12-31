;;;; a64fbplans.lisp - compact plan set for rec_a64flagbranch (A64 flag producers + B.cond).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("ADD-ADDSUB-IMM-64"
                         "ADDS-ADDSUB-IMM-32" "ADDS-ADDSUB-IMM-64"
                         "ADDS-ADDSUB-SHIFT-32" "ADDS-ADDSUB-SHIFT-64"
                         "ANDS-LOG-SHIFT-32" "ANDS-LOG-SHIFT-64"
                         "SUBS-ADDSUB-IMM-32" "SUBS-ADDSUB-IMM-64"
                         "SUBS-ADDSUB-SHIFT-32" "SUBS-ADDSUB-SHIFT-64"
                         "B-COND" "B-UNCOND")))
        (what "a64 -> x86-64, rec_a64flagbranch's instructions"))
    (run-sharded-plans
     (list (list :key "a64fbx86" :what what :isa 'isa.a64::a64 :parts 1 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
