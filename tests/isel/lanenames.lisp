;;;; lanenames.lisp - a lane body has as many parameters as it has operands, with no bound (isel_lanenames).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SIMP names a lane map's parameters %L0, %L1 ... in the order of their first use. The first 32 names are made at
;;;; load (core's MADE-NAMES), and the N64's VADDC on the Cell has a body of 49. Each body here is a sum in
;;;; which each parameter counts otherwise, so that a name given twice or an operand in another's place gives another sum.

(in-package :isel)

(let ((*print-pretty* nil))
  (dolist (n '(2 32 33 49))
    (let* ((params (loop for i below n collect (intern (format nil "P~D" i) :isel)))
           (args (loop for i below n collect (list :reg (intern (format nil "R~D" i) :isel))))
           ;; the last parameter is read first
           (body (let ((sum 0)) (loop for p in params for k from 1 do (setq sum `(+ (* ,k ,p) ,sum))) `(wrap 16 ,sum)))
           (new (simp `(vmap 16 (lambda ,params ,body) ,@args)))
           (names (second (third new)))
           (value (lambda (ps form as) (apply (eval `(lambda ,ps ,form)) (mapcar (lambda (a) (+ 3 (* 7 (position a args :test #'equal)))) as)))))
      (format t "~D operands: names ~(~A~) to ~(~A~), ~D distinct, the operands ~:[otherwise~;last first~], the sum ~:[otherwise~;the same~]~%"
              n (first names) (car (last names)) (length (remove-duplicates names)) (equal (cdddr new) (reverse args))
              (eql (funcall value params body args) (funcall value names (third (third new)) (cdddr new)))))))
