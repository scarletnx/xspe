;;;; lines.lisp - the rules of a 2D pixel as loops over a line (src/isa/nds2d/loops.lisp) against the line's own code,
;;;; on the random states of pixel.lisp: every pixel of a few lines of each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds2d)

(declaim (type (simple-array u32 (256)) *by-loops*))
(defvar *by-loops* (make-array 256 :element-type 'u32 :initial-element 0))

(defun loops-line (y wide)
  "line Y of the state by the loops -> how many of its WIDE pixels differ from the engine's own"
  (declare (type u32 y wide))
  (let ((p *p2*) (e (engine)) (wrong 0))
    (declare (type u32 wrong) (type e2d e))
    ;; first the loops, since E2D-LINE moves the rotated backgrounds' points on; the objects' line is the same for both
    (kind-case e (e2d-objects-agb e y) (e2d-objects e y))
    (p2-compose p e y)
    (dotimes (x wide) (setf (aref *by-loops* x) (aref (e2d-shown e) x)))
    (e2d-line e y)
    (dotimes (x wide) (unless (= (aref *by-loops* x) (aref (e2d-shown e) x)) (setq wrong (+ wrong 1))))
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
