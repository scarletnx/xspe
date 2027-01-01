;;;; clidioms.lisp - idiomatic CL control & predicate forms across core and isel passes
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Verifies that cond, when, unless, case, ecase, zerop, plusp, minusp, and null are handled
;;;; identically to raw if/=/</>/not by core:cl-idiom-desugar-1, core:body-steps,
;;;; isel::core-vocabulary-p, isel::simp, isel::if-forms, isel::symexec, isel::symexec-traps,
;;;; and isel::prove-same.
(in-package :isel)

(let ((*print-pretty* nil))
  ;; 1. core-vocabulary-p accepts all CL control forms including ecase
  (assert (every #'core-vocabulary-p
                 '((when (= a 0) (setf (:reg d) 1))
                   (unless (= a 0) (setf (:reg d) 2))
                   (cond ((zerop a) 1) ((plusp a) 2) (t 3))
                   (case op (0 10) ((1 2) 20) (otherwise 30))
                   (ecase op (0 10) ((1 2) 20) (3 30)))))

  ;; 2. simp normalizes zerop/plusp/minusp/null (unlocking downstream rules like (not (= a b)) -> (/= a b))
  (assert (equal (simp '(zerop (:reg a))) '(= (:reg a) 0)))
  (assert (equal (simp '(plusp (:reg a))) '(> (:reg a) 0)))
  (assert (equal (simp '(minusp (:reg a))) '(< (:reg a) 0)))
  (assert (equal (simp '(null (= (:reg a) 0))) '(/= (:reg a) 0)))
  (assert (equal (simp '(null (logbitp 0 (:reg a)))) '(not (logbitp 0 (:reg a)))))
  (assert (eql (simp '(if (zerop 0) 11 22)) 11))
  (assert (eql (simp '(if (plusp 5) 11 22)) 11))
  (assert (eql (simp '(if (minusp -1) 11 22)) 11))
  (assert (eql (simp '(if (null nil) 11 22)) 11))

  ;; 3. if-forms eliminates cond/when/unless/case/ecase, inlines gensym let keys for static-test-atoms/static-split,
  ;; and drops ecase (error ...) default so static-split sees only clean branches
  (dolist (f '((when (= a 0) 1)
               (unless (= a 0) 2)
               (cond ((= a 0) 1) ((= a 1) 2) (t 3))
               (case a (0 1) ((1 2) 2) (otherwise 3))
               (ecase a (0 1) (1 2))))
    (let ((g (if-forms f)))
      (assert (not (mentions-p g '(cond when unless case ecase))))))
  (let* ((*field-widths* '((op . 4)))
         (g-case (if-forms '(case (ldb (byte 2 0) op) (0 a) (1 b))))
         (g-ecase (if-forms '(ecase (ldb (byte 1 0) op) (0 a) (1 b))))
         (g-cond1 (if-forms '(cond ((= (ldb (byte 1 0) op) 1)) (t 0)))))
    (assert (equal (static-test-atoms g-case) '(op)))
    (assert (equal (static-test-atoms g-ecase) '(op)))
    (assert (equal (static-test-atoms g-cond1) '(op)))
    (assert (not (mentions-p g-case '(let))))
    (assert (not (mentions-p g-ecase '(let error))))
    (assert (not (mentions-p g-cond1 '(let)))))

  ;; 4. body-steps accepts ecase + zerop/plusp/minusp/null
  (let* ((*body-range* (lambda (x facts) (let ((*range-facts* facts)) (const-range x))))
         (ranges '((a 0 255) (op 0 3)))
         (s-ecase (body-steps '(ecase op (0 (+ a 1)) ((1 2) (+ a 2)) (3 a)) ranges))
         (s-preds (body-steps '(if (zerop a) 1 (if (plusp a) 2 (if (minusp a) 3 (if (null (= a 0)) 4 5)))) ranges)))
    (assert (consp s-ecase))
    (assert (consp s-preds)))

  ;; 5. symexec + prove-same: idiomatic bodies prove SAT-equal to raw if/=/</>/not
  (flet ((reg-val (writes) (cdr (assoc '(:reg 0) writes :test #'equal))))
    (let ((pairs
            (list
             (cons '((when (zerop (:reg 1)) (setf (:reg 0) (wrap 32 (+ (:reg 2) 1)))))
                   '((if (= (:reg 1) 0) (setf (:reg 0) (wrap 32 (+ (:reg 2) 1))) nil)))
             (cons '((unless (null (= (:reg 1) 0)) (setf (:reg 0) (wrap 32 (+ (:reg 2) 5)))))
                   '((if (not (= (:reg 1) 0)) nil (setf (:reg 0) (wrap 32 (+ (:reg 2) 5))))))
             (cons '((setf (:reg 0)
                           (cond ((zerop (:reg 1)) 10)
                                 ((plusp (sext 32 (:reg 1))) 20)
                                 ((minusp (sext 32 (:reg 1))) 30)
                                 (t 40))))
                   '((setf (:reg 0)
                           (if (= (:reg 1) 0) 10
                               (if (> (sext 32 (:reg 1)) 0) 20
                                   (if (< (sext 32 (:reg 1)) 0) 30 40))))))
             (cons '((setf (:reg 0)
                           (case op
                             (0 (wrap 32 (+ (:reg 1) 1)))
                             ((1 2) (wrap 32 (+ (:reg 1) 2)))
                             (otherwise (wrap 32 (+ (:reg 1) 3))))))
                   '((setf (:reg 0)
                           (if (= op 0) (wrap 32 (+ (:reg 1) 1))
                               (if (or (= op 1) (= op 2)) (wrap 32 (+ (:reg 1) 2))
                                   (wrap 32 (+ (:reg 1) 3)))))))
             (cons '((setf (:reg 0)
                           (ecase op
                             (0 (wrap 32 (+ (:reg 1) 7)))
                             (1 (wrap 32 (+ (:reg 1) 8)))
                             ((2 3) (wrap 32 (+ (:reg 1) 9))))))
                   '((setf (:reg 0)
                           (if (= op 0) (wrap 32 (+ (:reg 1) 7))
                               (if (= op 1) (wrap 32 (+ (:reg 1) 8))
                                   (if (or (= op 2) (= op 3)) (wrap 32 (+ (:reg 1) 9)) nil)))))))))
      (dolist (p pairs)
        (let* ((wa (symexec (car p)))
               (wb (symexec (cdr p)))
               (va (reg-val wa))
               (vb (reg-val wb))
               (pr (prove-same va vb :fields '((op . 2)) :reg-width 32)))
          (assert (eq (car pr) :proved) () "idiom mismatch: ~S vs ~S -> ~S" va vb pr)))))

  ;; 6. non-exhaustive ecase preserves (error "ecase") default so symexec & prove detect reachable mismatch
  (let* ((desug (cl-control-desugar-1 '(ecase op (0 10) (1 20))))
         (desug-id (cl-idiom-desugar-1 '(ecase op (0 10) (1 20))))
         (w-ec (symexec '((setf (:reg 0) (ecase op (0 10) (1 20))))))
         (pr-bad (prove-same (cdr (assoc '(:reg 0) w-ec :test #'equal))
                             '(if (= op 0) 10 (if (= op 1) 20 nil))
                             :fields '((op . 2)) :reg-width 32)))
    (assert (mentions-p desug '(error)))
    (assert (mentions-p desug-id '(error)))
    (assert (not (eq (car pr-bad) :proved))))

  ;; 7. symexec-traps (split-traps) recognizes raises inside unless, cond, case, ecase, and multi-form when
  (flet ((traps-of (forms)
           (multiple-value-bind (w ts) (symexec-traps forms)
             (declare (ignore w))
             ts)))
    (let ((t-unless (traps-of '((unless (= (:reg 1) 0) (core:raise :ill)) (setf (:reg 0) (:reg 2)))))
          (t-if-not (traps-of '((if (= (:reg 1) 0) nil (core:raise :ill)) (setf (:reg 0) (:reg 2)))))
          (t-cond   (traps-of '((cond ((= (:reg 1) 0) (core:raise :ill)) (t (setf (:reg 0) (:reg 2)))))))
          (t-if     (traps-of '((if (= (:reg 1) 0) (core:raise :ill) (setf (:reg 0) (:reg 2))))))
          (t-case   (traps-of '((case op (0 (core:raise :ill)) (t (setf (:reg 0) (:reg 2)))))))
          (t-if-op  (traps-of '((if (= op 0) (core:raise :ill) (setf (:reg 0) (:reg 2))))))
          (t-ecase  (traps-of '((ecase op (0 (core:raise :ill)) ((1 2 3) (setf (:reg 0) (:reg 2))))))))
      (assert (= (length t-unless) 1))
      (assert (equal t-unless t-if-not))
      (assert (equal t-cond t-if))
      (assert (equal t-case t-if-op))
      (assert (= (length t-ecase) 1))))

  (format t "clidioms: PASS~%"))
