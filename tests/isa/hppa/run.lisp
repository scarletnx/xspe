;;;; run.lisp - helpers for PA-RISC (HPPA) tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.hppa)

(defvar *fails* 0)
(defvar *checks* 0)

(defun mfn (m suffix)
  (symbol-function (intern (format nil "~A-~A" m suffix) :isa.hppa)))

(defun poke-words (at words)
  "write 32-bit big-endian instruction words into guest memory from AT"
  (loop for w in words for a from at by 4 do (mem-write 32 a w :be))
  at)

(defun setup (m words &key (pc #x1000))
  (poke-words pc words)
  (let ((cpu (make-hppa)))
    (funcall (mfn m "START") cpu pc)
    cpu))

(defun steps (m cpu &optional (n 1))
  (funcall (mfn m "RUN") cpu n)
  cpu)

(defun gr (cpu n) (aref (hppa-gr cpu) n))
(defun set-gr (cpu n v) (setf (aref (hppa-gr cpu) n) (ldb (byte 64 0) v)))
(defun fr (cpu n) (aref (hppa-fr cpu) n))
(defun set-fr (cpu n v) (setf (aref (hppa-fr cpu) n) (ldb (byte 64 0) v)))

(defun want (m what got expected)
  (let ((e (ldb (byte 64 0) expected)))
    (incf *checks*)
    (format t "~(~6A~) ~44A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" m what got (= got e) e)
    (unless (= got e) (incf *fails*))))

(defun summary ()
  (format t "~D checks, ~D wrong~%" *checks* *fails*))
