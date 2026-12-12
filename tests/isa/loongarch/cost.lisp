;;;; cost.lisp - LoongArch instruction pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(let ((ok t) (priced 0))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (dolist (i (isa-insn-list 'loongarch))
      (let ((u (la-insn-cost-units i)))
        (if (and (numberp u) (>= u 0))
            (incf priced)
            (check (format nil "price/~A" (insn-name i)) u "non-negative"))))
    (check "all-priced" priced 357)
    (check "mul-gt-add" (> (la-insn-cost-units 'mul.d) (la-insn-cost-units 'add.d)) t)
    (check "fdiv-gt-fadd" (> (la-insn-cost-units 'fdiv.d) (la-insn-cost-units 'fadd.d)) t))
  (format t "~A (~D instructions priced)~%" (if ok "PASS" "FAIL") priced)
  (unless ok (error "loongarch_cost failed")))
