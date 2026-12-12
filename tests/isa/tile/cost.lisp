;;;; cost.lisp - Tilera TILE-Gx generic CPU cost model test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

(let ((priced 0) (total 0))
  (dolist (isa '(tile-x0 tile-x1 tile-y0 tile-y1 tile-y2))
    (dolist (i (isa-insn-list isa))
      (setq total (+ total 1))
      (let ((u (tile-insn-cost-units i)))
        (when (and u (> u 0))
          (setq priced (+ priced 1))))))
  (format t "priced ~D/~D~%" priced total)
  (unless (= priced total)
    (error "tile_cost: only ~D/~D pipe encodings priced" priced total))
  (format t "ok~%"))
