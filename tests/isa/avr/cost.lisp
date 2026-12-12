;;;; cost.lisp - verify every AVR instruction is priced under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'avr))
    (incf total)
    (let ((u (avr-insn-cost-units i)))
      (when (and u (numberp u) (>= u 0))
        (incf priced))))
  (unless (= priced total)
    (error "avr_cost: only ~D/~D instructions priced" priced total))
  (format t "avr_cost ~D/~D priced OK~%" priced total))
