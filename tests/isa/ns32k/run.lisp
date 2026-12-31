;;;; run.lisp - helpers for NS32000 family tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(defvar *fails* 0)
(defvar *checks* 0)

(defun mfn (m suffix)
  (symbol-function (intern (format nil "~A-~A" m suffix) :isa.ns32k)))

(defun setup (forms &key (pc #x100) (sp #xE00))
  (let ((cpu (make-ns32k-cpu)))
    (ns32k-reset cpu pc sp)
    (ns32k-load cpu (ns32k-assemble forms pc) pc)
    cpu))

(defun steps (m cpu &optional (n 1))
  (dotimes (_i n) (funcall (mfn m "STEP") cpu))
  cpu)

(defun ns32k-ran (run forms)
  "a CPU that has run FORMS, 8 steps of RUN"
  (let ((cpu (setup forms))) (funcall run cpu 8) cpu))

(defun want (m what got expected)
  (incf *checks*)
  (format t "~(~8A~) ~42A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" m what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
