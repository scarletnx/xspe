;;;; run.lisp - helpers for Renesas RX tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defvar *fails* 0)
(defvar *checks* 0)

(defun mfn (m suffix)
  (symbol-function (intern (format nil "~A-~A" m suffix) :isa.rx)))

(defun poke-bytes (at bytes)
  (loop for b in bytes for a from at do (mem-write 8 a b :le))
  at)

(defun setup (m bytes &key (pc #x1000) (sp #x4000))
  (poke-bytes pc bytes)
  (let ((cpu (make-rx)))
    (funcall (mfn m "START") cpu pc sp)
    cpu))

(defun steps (m cpu &optional (n 1))
  (funcall (mfn m "RUN") cpu n)
  cpu)

(defun rr (cpu n) (aref (rx-r cpu) n))
(defun set-rr (cpu n v) (setf (aref (rx-r cpu) n) (ldb (byte 32 0) v)))

(defun want (m what got expected)
  (let ((e (ldb (byte 32 0) expected)))
    (incf *checks*)
    (format t "~(~5A~) ~44A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" m what got (= got e) e)
    (unless (= got e) (incf *fails*))))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
