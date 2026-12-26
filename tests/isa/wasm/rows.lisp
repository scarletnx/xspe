;;;; rows.lisp - the numeric instructions of the description, by its generated typing: what the tests of all of them run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *numbers* '(:i32 :i64 :f32 :f64 :v128))

  (defun engine-lanes (row)
    "the values of ROW's lane immediates to run, or (NIL) for none; NIL when it has other immediates"
    (let ((lane (find :lane (cddr (sixth row)) :key #'car)))
      (cond ((null (fourth row)) '(nil))
            ((equal (fourth row) '(:laneidx)) (remove-duplicates (list 0 (floor (third lane) 2) (1- (third lane)))))
            ((equal (fourth row) '(:lanes)) '(#x1F0E1D0C1B0A19081706150413021100 #x000102030405060708090A0B0C0D0E0F)))))

  (defun engine-rows ()
    "((production . lane immediate)...) of the numeric instructions"
    (loop for row in (reverse *productions*)
          for (pops pushes . premises) = (sixth row)
          when (and pops (= (length pushes) 1) (every (lambda (x) (member x *numbers*)) (append pops pushes))
                    (every (lambda (p) (eq (car p) :lane)) premises))
            append (mapcar (lambda (lane) (cons row lane)) (engine-lanes row)))))
