;;;; line.lisp - a line of a rectangle in runs of 64 pixels, through the pixel's rules as loops (loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VIP-DRAW-LINE (draw.lisp) again, for a machine whose build wrote the loops.

(in-package :isa.vbvip)

(defun vip-draw-line (vip register x0 x1)
  (declare (type vip vip) (type u32 register) (type s32 x0 x1))
  (dotimes (k 5)
    (setf (aref (vip-program vip) k) (vip-word k register)))
  (when (= (vbpx-loops-load vip (vip-program vip) 5) 0)
    (host-write-string "vbvip: the loops refuse the pixel's program of register ") (host-write-hex register 8) (host-newline)
    (return-from vip-draw-line nil))
  (let ((left (- (+ x1 1) x0)) (px x0) (sy (vip-sy vip)))
    (declare (type s32 left px) (type u32 sy))
    (loop while (> left 0) do
      (let ((n (min 64 left)))
        (declare (type s32 n))
        (dotimes (i n)
          (setf (vbpx-loops-at i px) (wrap 32 (+ px i))
                (vbpx-loops-at i sy) sy))
        (vbpx-loops-run vip n)
        (setq px (+ px n) left (- left n)))))
  nil)
