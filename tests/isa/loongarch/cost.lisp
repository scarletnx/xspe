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
    (check "all-priced" priced 1723)
    ;; the vector unit's classes, not the scalar ones
    (check "vmul-gt-vadd" (> (la-insn-cost-units 'vmul.w) (la-insn-cost-units 'vadd.w)) t)
    (check "vfdiv-gt-vfadd" (> (la-insn-cost-units 'vfdiv.d) (la-insn-cost-units 'vfadd.d)) t)
    (check "xvadd-as-vadd" (la-insn-cost-units 'xvadd.w) (la-insn-cost-units 'vadd.w))
    (check "mul-gt-add" (> (la-insn-cost-units 'mul.d) (la-insn-cost-units 'add.d)) t)
    (check "fdiv-gt-fadd" (> (la-insn-cost-units 'fdiv.d) (la-insn-cost-units 'fadd.d)) t))
  (format t "~A (~D instructions priced)~%" (if ok "PASS" "FAIL") priced)
  (unless ok (error "loongarch_cost failed")))
