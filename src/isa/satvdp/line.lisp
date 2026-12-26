;;;; line.lisp - a VDP1 rectangle's pixels in lines of 64, through the pixel's rules as loops (loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VDP1-PIXELS (vdp1.lisp) again, for a machine whose build wrote the loops. The pixels of a line do not see what the others of it
;;;; store: here each has a place of its own in the frame buffer, and no dot is read from there.

(in-package :isa.satvdp)

(defun vdp1-pixels (p)
  (declare (type vdp1 p))
  (if (= (vdp1-loops-load p *vdp1-pixel* *vdp1-pixel-n*) 0)
      (vdp1-one-by-one p)
      (let ((held 0))
        (declare (type (integer 0 64) held))
        (do-vdp1-rows (p y)
          (let ((x (vdp1-x0 p)) (past (vdp1-x1 p)))
            (declare (type u32 x past))
            (loop while (< x past) do
              (let ((to (min 64 (+ held (- past x)))))
                (declare (type (integer 0 64) to))
                (loop for i from held below to do
                  (setf (vdp1-loops-at i x) x (vdp1-loops-at i y) y (vdp1-loops-at i before) (vdp1-before p))
                  (setq x (+ x 1)))
                (setq held to)
                (when (= held 64) (vdp1-loops-run p 64) (setq held 0))))))
        (when (> held 0) (vdp1-loops-run p held))))
  nil)
