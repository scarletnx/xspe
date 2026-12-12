;;;; run.lisp - shared test harness helpers for Adapteva Epiphany tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(defvar *ep-pass* 0)
(defvar *ep-fail* 0)

(defun ep-check (label got want)
  (if (eql got want)
      (incf *ep-pass*)
      (progn
        (incf *ep-fail*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

(defun ep-load-bytes (base bytes)
  (let ((a base))
    (dolist (b bytes)
      (mem-write 8 a b :le)
      (incf a))))

(defun ep-load-array (base arr)
  (dotimes (i (length arr))
    (mem-write 8 (+ base i) (aref arr i) :le)))

(defun ep-report (suite)
  (format t "~A: ~D passed, ~D failed~%" suite *ep-pass* *ep-fail*)
  (when (> *ep-fail* 0)
    (error "~A: ~D failures" suite *ep-fail*)))
