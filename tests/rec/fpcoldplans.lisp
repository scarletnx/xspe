;;;; fpcoldplans.lisp - rec_fpcold's plans: those of the floats its programs have, and of what stands around them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before the recompiler's glue (src/rec/ppc.lisp), which asks the pair for every instruction's plans where no
;;;; tilings are given it. With no build's mode the FPSCR is kept (src/isa/ppc/fpu.lisp), as in an mle or lle build.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *fpcold-floats*
    '((isa.ppc::fadd 2) (isa.ppc::fmul 2) (isa.ppc::fadds 2) (isa.ppc::fmuls 2) (isa.ppc::fnmsubs 3) (isa.ppc::frsp 1)
      (isa.ppc::fcfid 1))
    "the floats under test, each with the number of its operands")
  (defparameter *fpcold-plans*
    (car (auto-pair-plans "isa.ppc::ppu -> x86-64, rec_fpcold's instructions" 'isa.ppc::ppu (isel-host :x86)
                          :names (append (mapcar #'first *fpcold-floats*) '(isa.ppc::vmaddfp isa.ppc::addi isa.ppc::lfd isa.ppc::stfd isa.ppc::mffs))
                          :strategy :best :narrow-scalar t)))
  (defun ppu-x86-tilings () *fpcold-plans*)

  (defun fpcold-cases (name)
    "for each value of RN, the trapped variants of NAME's plans that stand under one's guards: 2 where exact zeros have a
     case of their own. 0 for a value with fewer than to nearest: which of the two it has is not known here"
    (flet ((under (rn)
             (let ((traps (remove-if-not (lambda (v)
                                           (and (assoc '(:trap) (third v) :test #'equal)
                                                (notany (lambda (g) (and (seed-guard-p g) (equal (subseq g 2 4) '(0 2)) (/= (fifth g) rn)))
                                                        (second v))))
                                         (rest (assoc name *fpcold-plans*)))))
               (reduce #'max (mapcar (lambda (v) (count (second v) traps :key #'second :test #'equal)) traps) :initial-value 0))))
      (loop with nearest = (under 0) for rn below 4 for n = (under rn) collect (if (< n nearest) 0 n))))

  (defun fpcold-whole-p (name)
    "has NAME a trapped plan and behind it, under the same guards, one that leaves nothing?"
    (let ((plans (rest (assoc name *fpcold-plans*))))
      (flet ((trap (v) (assoc '(:trap) (third v) :test #'equal)))
        (some (lambda (v) (and (trap v) (some (lambda (u) (and (not (trap u)) (equal (second u) (second v)))) (cdr (member v plans)))))
              plans)))))
