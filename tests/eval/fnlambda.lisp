;; SPDX-License-Identifier: GPL-3.0-or-later
;; %FN-LAMBDA (tools/ctil/src/eval.c): a Lisp function's (params . body), as isel's PURE-DEFINITION-P reads it;
;; NIL for a primitive, a macro, an unbound name or anything that is no function. ctil's own: no ECL oracle
(defun fnl-add (a b) (+ a b))
(defmacro fnl-twice (x) `(* 2 ,x))
(format t "a defun by name: ~S~%" (%fn-lambda 'fnl-add))
(format t "the same function object: ~S~%" (equal (%fn-lambda #'fnl-add) (%fn-lambda 'fnl-add)))
(format t "a lambda: ~S~%" (%fn-lambda (lambda (x &optional (y 3)) (list x y))))
(format t "a primitive: ~S~%" (%fn-lambda 'car))
(format t "a macro: ~S~%" (%fn-lambda 'fnl-twice))
(format t "an unbound name: ~S~%" (%fn-lambda 'fnl-nothing))
(format t "a number: ~S~%" (%fn-lambda 42))
