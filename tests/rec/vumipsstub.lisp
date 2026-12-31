;;;; vumipsstub.lisp - one R5900 plan for VU1 tests that load src/rec/mips.lisp beside src/rec/vu.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; rec_vu1_x86, rec_vu1_flags and rec_bytes_vu1 load src/rec/mips.lisp beside src/rec/vu.lisp to keep
;;;; their emit.lisp layouts checked together (a guest file once wrote VU1's VI at MIPS GPR offsets),
;;;; without executing any MIPS instruction. Pre-populating *MIPSX86-AUTO* with one instruction's proved
;;;; plan satisfies MIPS-REC-ROWS while avoiding a full unsharded R5900 search inside every VU1 test.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((r (auto-pair-plans "r5900 -> x86, vu1 coexistence stub" 'isa.mips::r5900 (isel-host :x86)
                            :names '(isa.mips::addu))))
    (setq *mipsx86-auto*
          (cons (mapcar (lambda (e) (list* (first e) 'isa.mips::r5900 (cdr e))) (car r))
                (mapcar (lambda (e) (list (first e) 'isa.mips::r5900 (second e))) (cdr r))))))
