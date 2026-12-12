;;;; cost.lisp - verify every OpenRISC 1000 instruction is priced under generic-cpu.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'or1k))
    (incf total)
    (let ((u (or1k-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "or1k_cost: only ~D/~D priced" priced total))
  (format t "or1k_cost ~D/~D priced OK~%" priced total))
