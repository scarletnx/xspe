;;;; cost.lisp - verify every LatticeMico32 instruction is priced under generic-cpu.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'lm32))
    (incf total)
    (let ((u (lm32-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "lm32_cost: only ~D/~D priced" priced total))
  (format t "lm32_cost ~D/~D priced OK~%" priced total))
