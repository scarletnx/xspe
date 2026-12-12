;;;; cost.lisp - ARC instruction pricing under core's generic CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

(let ((ok t) (priced 0))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (dolist (i (append (isa-insn-list 'arc32) (isa-insn-list 'arc16)))
      (let ((u (arc-insn-cost-units i)))
        (if (and (numberp u) (>= u 0))
            (incf priced)
            (check (format nil "price/~A" (insn-name i)) u "non-negative"))))
    (check "all-priced" priced 1472))
  (format t "~A (~D ARC instructions priced)~%" (if ok "PASS" "FAIL") priced)
  (unless ok (error "arc_cost failed")))
