;;;; run.lisp - test harness helpers for TI C6x evaluation tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defvar *pass* 0)
(defvar *fail* 0)

(defun chk (label got want)
  (if (equal got want)
      (incf *pass*)
      (progn
        (incf *fail*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

(defun summary (suite)
  (format t "~A: ~D passed, ~D failed~%" suite *pass* *fail*)
  (unless (= *fail* 0) (error "~A had ~D failures" suite *fail*)))

(defun run-c6x (model prog &key (pc #x100) (sp #x800) (steps 64) aregs bregs mem)
  (let ((cpu (make-c6x-cpu))
        (start-fn (c6x-sym model 'start))
        (run-fn   (c6x-sym model 'run)))
    (funcall start-fn cpu pc sp)
    (dolist (rv aregs) (setf (aref (c6x-a cpu) (first rv)) (second rv)))
    (dolist (rv bregs) (setf (aref (c6x-b cpu) (first rv)) (second rv)))
    (dolist (mv mem) (c6x-mem-w32 cpu (first mv) (second mv)))
    (c6x-load-program cpu pc prog)
    (funcall run-fn cpu steps)
    cpu))
