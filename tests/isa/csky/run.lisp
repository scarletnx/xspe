;;;; run.lisp - test harness helpers for C-SKY evaluation tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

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

(defun run-v1 (prog &key (pc #x100) (sp #x800) (steps 64) regs mem)
  (let ((cpu (make-csky-cpu)))
    (ck610-start cpu pc sp)
    (dolist (rv regs) (setf (aref (csky-r cpu) (first rv)) (second rv)))
    (dolist (mv mem) (csky-mem-w32 cpu (first mv) (second mv)))
    (csky-load-program cpu pc prog)
    (ck610-run cpu steps)
    cpu))

(defun run-v2 (model prog &key (pc #x100) (sp #x800) (steps 64) regs fregs mem)
  (let ((cpu (make-csky-cpu))
        (start-fn (csky-sym model 'start))
        (run-fn   (csky-sym model 'run)))
    (funcall start-fn cpu pc sp)
    (dolist (rv regs) (setf (aref (csky-r cpu) (first rv)) (second rv)))
    (dolist (fv fregs) (setf (aref (csky-fr cpu) (first fv)) (second fv)))
    (dolist (mv mem) (csky-mem-w32 cpu (first mv) (second mv)))
    (csky-load-program cpu pc prog)
    (funcall run-fn cpu steps)
    cpu))
