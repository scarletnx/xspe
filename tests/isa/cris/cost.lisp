;;;; cost.lisp - verify every CRISv32 instruction is priced under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'cris))
    (incf total)
    (let ((u (cris-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "cris_cost: only ~D/~D instructions priced" priced total))
  (format t "cris_cost ~D/~D priced OK~%" priced total))
