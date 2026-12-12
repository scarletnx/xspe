;;;; run.lisp - helpers for Am29000/Am29050 family tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(defvar *fails* 0)
(defvar *checks* 0)

(defun mfn (m suffix)
  (symbol-function (intern (format nil "~A-~A" m suffix) :isa.amd29k)))

(defun setup (forms &key (pc #x100) (sp #x200))
  (let ((cpu (make-a29k-cpu)))
    (a29k-reset cpu pc sp)
    (a29k-load cpu (a29k-assemble forms pc) pc)
    cpu))

(defun steps (m cpu &optional (n 1))
  (dotimes (_i n) (funcall (mfn m "STEP") cpu))
  cpu)

(defun want (m what got expected)
  (incf *checks*)
  (format t "~(~8A~) ~42A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" m what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
