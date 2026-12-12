;;;; run.lisp - shared test harness helpers for MN10300 / AM33 / AM33-2 tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(defvar *mn-pass* 0)
(defvar *mn-fail* 0)

(defun mn-check (label got want)
  (if (eql got want)
      (incf *mn-pass*)
      (progn
        (incf *mn-fail*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

(defun mn-load-bytes (base bytes)
  (let ((a base))
    (dolist (b bytes)
      (mem-write 8 a b :le)
      (incf a))))

(defun mn-load-array (base arr)
  (dotimes (i (length arr))
    (mem-write 8 (+ base i) (aref arr i) :le)))

(defun mn-report (suite)
  (format t "~A: ~D passed, ~D failed~%" suite *mn-pass* *mn-fail*)
  (when (> *mn-fail* 0)
    (error "~A: ~D failures" suite *mn-fail*)))
