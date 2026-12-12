;;;; cost.lisp - verify every NEC V810 / VUE instruction is priced under generic-cpu.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'v810))
    (incf total)
    (let ((u (v810-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "v810_cost: only ~D/~D priced" priced total))
  (format t "v810_cost ~D/~D priced OK~%" priced total))
