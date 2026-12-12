;;;; cost.lisp - MicroBlaze instruction pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(let ((ok t) (priced 0))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (dolist (i (isa-insn-list 'microblaze))
      (let ((u (mb-insn-cost-units i)))
        (if (and (numberp u) (>= u 0))
            (incf priced)
            (check (format nil "price/~A" (insn-name i)) u "non-negative"))))
    (check "all-priced" priced 146)
    (check "mul-gt-add" (> (mb-insn-cost-units 'mul) (mb-insn-cost-units 'addk)) t)
    (check "fdiv-gt-fadd" (> (mb-insn-cost-units 'fdiv) (mb-insn-cost-units 'fadd)) t))
  (format t "~A (~D instructions priced)~%" (if ok "PASS" "FAIL") priced)
  (unless ok (error "microblaze_cost failed")))
