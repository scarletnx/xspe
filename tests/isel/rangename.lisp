;;;; rangename.lisp - RANGE-REWRITE-NAME finds what a walk of every rewrite finds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; COVER-REWRITTEN asks, for every form the cover rewrites to, which range rewrite made it. It looked for it
;;;; by unifying every range rewrite of *REWRITES* with the expression; it looks in REWRITE-INDEX now, and
;;;; unifies only a rewrite whose pattern and replacement can fit. The walk of every rewrite is written here
;;;; and the two must name the same one, for each range rewrite loaded, for two of one pattern (the first
;;;; wins) and for forms that none made.

(in-package :isel)

(defrewrite rangename-first (a b) (logxor a b) (logxor b a) :widths ((a 8) (b 8)))
(defrewrite rangename-second (a b) (logxor a b) (logxor b a) :widths ((a 16) (b 16)))

(defun rangename-walked (expr form)
  (loop for (name vars pattern replacement widths) in *rewrites*
        when (and widths
                  (let ((b (rewrite-applies vars pattern widths expr)))
                    (and (not (eq b :fail)) (equal (sublis b replacement) form))))
          return name))

(defun rangename-check (what expr form &optional (want :walked))
  (let ((got (range-rewrite-name expr form))
        (walked (rangename-walked expr form)))
    (unless (and (eq got walked) (or (eq want :walked) (eq got want)))
      (error "~A: ~S of ~S: ~S, the walk ~S, wanted ~S" what form expr got walked want))
    got))

;; every range rewrite loaded, on operands of one bit (they fit every width)
(let ((named 0) (all 0))
  (loop for (name vars pattern replacement widths) in *rewrites*
        when widths
          do (incf all)
             (let* ((operands (loop for v in vars for i from 0
                                    collect (cons v (if (assoc v widths) `(wrap 1 (:reg ,i)) 1))))
                    (expr (sublis operands pattern))
                    (b (rewrite-applies vars pattern widths expr)))
               (unless (eq b :fail)
                 (when (rangename-check name expr (sublis b replacement)) (incf named)))))
  (format t "range rewrites: ~D, named ~D~%" all named)
  (when (< named 2) (error "only ~D range rewrites were named" named)))

(let ((x '(logxor (wrap 8 (:reg 0)) (wrap 8 (:reg 1))))
      (y '(logxor (wrap 8 (:reg 1)) (wrap 8 (:reg 0))))
      (wide '(logxor (wrap 12 (:reg 0)) (wrap 12 (:reg 1))))
      (swapped '(logxor (wrap 12 (:reg 1)) (wrap 12 (:reg 0)))))
  (rangename-check "two of one pattern" x y 'rangename-first)
  (rangename-check "the first's widths too small" wide swapped 'rangename-second)
  (rangename-check "a form none made" x x nil)
  (rangename-check "another head" x '(logior (wrap 8 (:reg 1)) (wrap 8 (:reg 0))) nil)
  (rangename-check "an atom" '(:reg 0) x nil)
  (rangename-check "an atom for a form" x 0 nil))
