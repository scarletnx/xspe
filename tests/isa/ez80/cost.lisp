;;;; cost.lisp - Zilog eZ80 instruction pricing across all 5 tables under generic-cpu.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ez80)

(let ((ok t) (priced 0))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (dolist (isa '(ez80 ez80cb ez80ed ez80dd ez80fd))
      (dolist (i (isa-insn-list isa))
        (let ((u (ez80-insn-cost-units i isa)))
          (if (and (numberp u) (>= u 0))
              (incf priced)
              (check (format nil "price/~A/~A" isa (insn-name i)) u "non-negative")))))
    (check "all-839-priced" priced 839))
  (format t "~A (~D instructions priced)~%" (if ok "PASS" "FAIL") priced)
  (unless ok (error "ez80_cost failed")))
