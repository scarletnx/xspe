;;;; cost.lisp - verify every SPARC instruction is priced under generic-cpu.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'sparc))
    (incf total)
    (let ((u (sparc-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "sparc_cost: only ~D/~D priced" priced total))
  (format t "sparc_cost ~D/~D priced OK~%" priced total))
