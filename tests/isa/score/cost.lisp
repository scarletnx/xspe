;;;; cost.lisp - Sunplus S+core 7 generic CPU cost model coverage test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(let ((n 0) (priced 0))
  (dolist (isa '(score32 score16))
    (dolist (i (isa-insn-list isa))
      (setq n (+ n 1))
      (let ((u (score-insn-cost-units i isa)))
        (when (and u (> u 0))
          (setq priced (+ priced 1))))))
  (format t "priced ~D/~D~%" priced n)
  (unless (= n priced)
    (error "score_cost: only ~D/~D priced" priced n))
  (format t "ok~%"))
