;;;; cost.lisp - Blackfin generic CPU cost model test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(let ((priced 0) (total 0))
  (dolist (i (append (isa-insn-list 'bfin16) (isa-insn-list 'bfin32)))
    (setq total (+ total 1))
    (let ((u (bfin-insn-cost-units i)))
      (when (and u (> u 0))
        (setq priced (+ priced 1)))))
  (format t "priced ~D/~D~%" priced total)
  (unless (= priced total)
    (error "bfin_cost: only ~D/~D formats priced" priced total))
  (format t "ok~%"))
