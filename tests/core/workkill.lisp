;;;; workkill.lisp - ctil killed while its workers run (tests/core/workkill.sh, CTIL_WORKERS=3).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 12 items of 30 seconds each, by the clock. An item makes the file
;;;; <its number> in *MARKS* (the script gives the directory) when it begins,
;;;; so the script knows that a worker runs, and how many items began.

(in-package :core)

(defun long-item (i)
  (with-open-file (s (format nil "~A/~D" *marks* i) :direction :output)
    (format s "~D~%" i))
  (let ((end (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
    (loop while (< (get-internal-real-time) end)))
  i)

(worker-map #'long-item (loop for i from 1 to 12 collect i) :what "the test's search")
(format t "not reached~%")
