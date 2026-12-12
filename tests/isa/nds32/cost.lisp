;;;; cost.lisp - NDS32 instruction pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(let ((ok t) (priced 0))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (dolist (i (append (isa-insn-list 'nds32) (isa-insn-list 'nds16)))
      (let ((u (nds-insn-cost-units i)))
        (if (and (numberp u) (>= u 0))
            (incf priced)
            (check (format nil "price/~A" (insn-name i)) u "non-negative"))))
    (check "all-priced" priced 386)
    (check "mul-gt-add" (> (nds-insn-cost-units 'mul) (nds-insn-cost-units 'add)) t)
    (check "fdivd-gt-faddd" (> (nds-insn-cost-units 'fdivd) (nds-insn-cost-units 'faddd)) t))
  (format t "~A (~D NDS32 instructions priced)~%" (if ok "PASS" "FAIL") priced)
  (unless ok (error "nds32_cost failed")))
