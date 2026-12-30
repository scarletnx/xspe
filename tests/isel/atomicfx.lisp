;;;; atomicfx.lisp - a memory write whose result nobody reads stays a write (symexec): a
;;;; compare-and-swap or an atomic whose word goes to the zero register, or to no register at all
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((*print-pretty* nil))
  ;; every writer of a space that a DEFCALL is checked against is one symexec keeps
  (format t "writers symexec may drop: ~S~%"
          (remove-if (lambda (s) (member (symbol-name s) *effectful-vocabulary* :test #'string=))
                     (append (mapcar #'car core::*call-space-writers*) '(cas-mem cas-mem128 rmw-mem))))
  (flet ((kept (form)
           (let ((w (symexec (list form))))
             (format t "~(~A~)~%" form)
             (format t "  effects kept: ~(~S~)~%"
                     (loop for (place) in w when (and (consp place) (eq (car place) :effect)) collect (second place))))))
    ;; the value of each bound and read by nothing
    (kept '(let ((old (cas-mem 32 a o n))) (setf (:reg 1) 5)))
    (kept '(let ((ok (cas-mem128 a lo hi newlo newhi))) (setf (:reg 1) 5)))
    (kept '(let ((old (rmw-mem 32 a :add v))) (setf (:reg 1) 5)))
    ;; under a test, and read only by a write that a field takes away (A64's STXR with WZR)
    (kept '(let ((ok (and (= on 1) (= (cas-mem 32 a o n) 1)))) (when (/= rs 31) (setf (:reg 1) ok))))
    (kept '(rmw-mem 32 a :add v))))
