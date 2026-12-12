;;;; cost.lisp - Fujitsu FR-V generic CPU cost model test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(let ((priced 0) (total 0))
  (dolist (i (isa-insn-list 'frv))
    (setq total (+ total 1))
    (let ((u (frv-insn-cost-units i)))
      (when (and u (> u 0))
        (setq priced (+ priced 1)))))
  (format t "priced ~D/~D~%" priced total)
  (unless (= priced total)
    (error "frv_cost: only ~D/~D instructions priced" priced total))
  (format t "ok~%"))
