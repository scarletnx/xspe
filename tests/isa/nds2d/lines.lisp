;;;; lines.lisp - the rules of a 2D pixel as loops over a line (src/isa/nds2d/loops.lisp) against the line's own code,
;;;; on the random states of pixel.lisp: every pixel of a few lines of each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds2d)

(defun loops-line (y wide)
  "line Y of the state by the loops -> how many of its WIDE pixels differ from the engine's own"
  (declare (type u32 y wide))
  (let ((p *p2*) (e (engine)) (wrong 0))
    (declare (type u32 wrong) (type e2d e))
    (some-line y)
    (if (= (p2-loops-load p (p2-program p) (p2-steps p)) 0)
        (setq wrong wide)
        (let ((from 0))
          (declare (type u32 from))
          (loop while (< from wide) do
            (let ((n (min 64 (- wide from))))
              (declare (type (integer 0 64) n))
              (dotimes (i n)
                (let ((x (+ from i)))
                  (setf (p2-loops-at i x) x (p2-loops-at i o-col) (judge-in 4 x) (p2-loops-at i o-prio) (judge-in 5 x)
                        (p2-loops-at i o-kind) (judge-in 6 x) (p2-loops-at i o-alpha) (judge-in 7 x) (p2-loops-at i o-win) (judge-in 8 x))
                  (setf (p2-loops-at i bg 0) (judge-in 0 x) (p2-loops-at i bg 1) (judge-in 1 x)
                        (p2-loops-at i bg 2) (judge-in 2 x) (p2-loops-at i bg 3) (judge-in 3 x))))
              (p2-loops-run p n)
              (dotimes (i n)
                (unless (= (p2-loops-at i out) (aref (e2d-shown e) (+ from i))) (setq wrong (+ wrong 1))))
              (setq from (+ from n))))))
    wrong))

(define-entry main "main" ()
  (fill-memories)
  (let ((wrong 0) (seen 0))
    (declare (type u32 wrong seen))
    (dotimes (s 96)
      (let ((engine (mod s 3)))
        (some-state engine)
        (dotimes (l 2)
          (let ((wide (if (= engine 2) 240 256)))
            (setq wrong (+ wrong (loops-line (judge-below (if (= engine 2) 160 192)) wide)) seen (+ seen wide))))))
    (host-write-string "nds2d-lines: ") (host-write-udec seen) (host-write-string " pixels, ") (host-write-udec wrong) (host-write-string " differ") (host-newline)
    (if (= wrong 0) 0 1)))
