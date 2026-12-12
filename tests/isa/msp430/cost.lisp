;;;; cost.lisp - verify every MSP430 / MSP430X instruction is priced under generic-cpu.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'msp430))
    (incf total)
    (let ((u (msp430-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "msp430_cost: only ~D/~D priced" priced total))
  (format t "msp430_cost ~D/~D priced OK~%" priced total))
