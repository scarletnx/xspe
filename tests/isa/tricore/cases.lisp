;;;; cases.lisp - runs the groups of qcases.lisp and hcases.lisp as programs on TC1.6.2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(defun run-group (group)
  "Run GROUP's image and look at what it stores to the test device."
  (let ((cpu (make-tricore)) (steps 0))
    (dolist (s (image-segments group)) (tc-write-code (first s) (rest s)))
    (tc-store 32 +image-testdev+ #xFFFFFFFF)
    (tc162-start cpu +image-base+)
    (setf (tricore-psw cpu) #xB80 (tricore-sys-mode cpu) 1)
    (loop while (and (= (tc-load 32 +image-testdev+) #xFFFFFFFF) (= (tricore-exc cpu) 0) (< steps 100000))
          do (tc162-step cpu) (incf steps))
    (let ((r (tc-load 32 +image-testdev+)))
      (unless (= r 0)
        (error "FAIL ~A: case ~D (trap ~D, D6 #x~8,'0X D7 #x~8,'0X D10 #x~8,'0X, want #x~8,'0X)" (first group) r
               (tricore-exc cpu) (aref (tricore-d cpu) 6) (aref (tricore-d cpu) 7) (aref (tricore-d cpu) 10)
               (aref (tricore-d cpu) 9))))))

(let ((groups (append *tc-qemu-groups* *tc-hand-groups* *tc-manual-groups*)))
  (dolist (g groups) (run-group g))
  (format t "tricore_cases: ~D groups, ~D cases OK~%" (length groups)
          (reduce #'+ (mapcar (lambda (g) (length (cddr g))) groups))))
