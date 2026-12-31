;; PLAN-FORM-SUM (src/core/dag.lisp) knows a subplan again by its number. Two forms that the caller's numbers do not
;; cover are not taken for one: with all numbered the sum is 3, without it is an error that names the form.
(in-package :core)
(let* ((leaf '(:leaf (:reg a)))
       (plan (list :op 'add :v128 '(:v128 :v128) (list :op 'neg :v128 '(:v128) leaf) (list :op 'abs :v128 '(:v128) leaf)))
       (all (make-hash-table :test 'eq)) (top (make-hash-table :test 'eq)))
  (plan-node-id plan all (make-hash-table :test 'equal) (list 0))
  (setf (gethash plan top) 1)
  (flet ((forms (ids) (plan-form-sum plan :v128 (lambda (p) (declare (ignore p)) 1) ids '(:v128) (lambda (p k) (declare (ignore p k)) 0))))
    (format t "all numbered: ~D forms~%" (forms all))
    (format t "the top alone numbered: ~D forms~%" (forms top))))
