;;;; run.lisp - helpers for H8/300 family tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defvar *fails* 0)
(defvar *checks* 0)

(defun mfn (m suffix)
  (symbol-function (intern (format nil "~A-~A" m suffix) :isa.h8300)))

(defun level (m) (model-prop (h8300-model-isa m) :level))

(defun poke-bytes (at bytes)
  (loop for b in bytes for a from at do (mem-write 8 a b :be))
  at)

(defun setup (m forms &key (pc #x1000) (sp #x8000))
  (poke-bytes pc (h8300-assemble m forms pc))
  (let ((cpu (make-h8-cpu)))
    (funcall (mfn m "START") cpu pc sp)
    cpu))

(defun steps (m cpu &optional (n 1))
  (dotimes (i n) (funcall (mfn m "STEP") cpu))
  cpu)

(defun want (m what got expected)
  (incf *checks*)
  (format t "~(~6A~) ~42A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" m what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
