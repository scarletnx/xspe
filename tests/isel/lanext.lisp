;;;; lanext.lisp - DAG-LANE-EXTRACT scoping and value equivalence tests
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)

(let ((samples '(#x00000000000000000000000000000000
                 #x0123456789abcdef1122334455667788
                 #xffffffffdeadbeefcafebabe00000001)))
  (labels ((eval-with-x (form val)
             (eval `(let ((x ,val)) (declare (ignorable x)) ,form)))
           (check-case (name expr w)
             (let ((n (floor 128 w))
                   (ok t))
               (dotimes (k n)
                 (let ((ex (core:dag-lane-extract expr w k)))
                   (when (eq ex :fail) (setq ok nil))
                   (unless (eq ex :fail)
                     (dolist (val samples)
                       (let ((got (ldb (byte w 0) (eval-with-x ex val)))
                             (want (ldb (byte w (* k w)) (eval-with-x expr val))))
                         (unless (= got want)
                           (format t "FAIL ~A lane ~D val #x~X: got #x~X want #x~X (ex=~S)~%"
                                   name k val got want ex)
                           (setq ok nil)))))))
               (format t "~A: ~S~%" name ok))))
    ;; 1. LET with shadowed outer variable name: W must read outer V (7), not inner V (5)
    (check-case "let-shadow"
                '(let ((v 7))
                   (vmap 32 (lambda (e) (let ((v 5) (w (+ v 1))) (declare (ignorable v)) (+ e w))) x))
                32)
    ;; 2. LET* with shadowed outer variable name: W must read inner V (5), not outer V (7)
    (check-case "let*-shadow"
                '(let ((v 7))
                   (vmap 32 (lambda (e) (let* ((v 5) (w (+ v 1))) (+ e w))) x))
                32)
    ;; 3. Nested LAMBDA (inner VMAP) with parameter shadowing outer V
    (check-case "nested-vmap-lambda-shadow"
                '(let ((v 7))
                   (vmap 64 (lambda (e) (vmap 32 (lambda (v) (+ v 1)) e)) x))
                64)
    ;; 4. Nested FUNCALL LAMBDA with parameter shadowing outer V
    (check-case "nested-funcall-lambda-shadow"
                '(let ((v 7))
                   (vmap 32 (lambda (e) (+ (funcall (lambda (v) (+ v 3)) e) v)) x))
                32)
    ;; 5. Multi-form LET and LET* bodies (must evaluate and return the last form, not the first)
    (check-case "let-multiform"
                '(let ((v 7))
                   (vmap 32 (lambda (e)
                              (let ((a (+ e v)))
                                (declare (ignorable a))
                                (+ a 1)
                                (+ a 2)))
                         x))
                32)
    (check-case "let*-multiform"
                '(let ((v 7))
                   (vmap 32 (lambda (e)
                              (let* ((v 5) (a (+ e v)))
                                (declare (ignorable a))
                                (+ a 10)
                                (+ a 20)))
                         x))
                32)
    ;; 6. COND and CASE inside VMAP body referencing outer V
    (check-case "cond-case-outer"
                '(let ((v 7))
                   (vmap 32 (lambda (e)
                              (+ (cond ((= v 7) (+ e 3)) (t (+ e 9)))
                                 (case v (7 4) (otherwise 0))))
                         x))
                32)))
