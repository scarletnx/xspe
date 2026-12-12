;;;; cost.lisp - verify every M32R2 instruction is priced under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m32r)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'm32r))
    (incf total)
    (let ((u (m32r-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "m32r_cost: only ~D/~D instructions priced" priced total))
  (format t "m32r_cost ~D/~D priced OK~%" priced total))
