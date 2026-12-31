;;;; a64clockplans.lisp - rec_a64_x86_clock's plans: A64 CNTPCT_EL0 / CNTVCT_EL0 native lowering on x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("MRS-CNTPCT-EL0" "MRS-CNTVCT-EL0"
                         "ADD-ADDSUB-IMM-64" "SUBS-ADDSUB-SHIFT-64" "B-COND")))
        (what "a64 -> x86-64, rec_a64_x86_clock's instructions"))
    (run-sharded-plans
     (list (list :key "a64x86" :what what :isa 'isa.a64::a64 :parts 1 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
