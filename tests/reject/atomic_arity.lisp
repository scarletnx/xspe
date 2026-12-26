;; SPDX-License-Identifier: GPL-3.0-or-later
;; atomic-set-aref with wrong argument count is refused
(in-package :core)
(declaim (type (simple-array u64 (4)) *a*))
(defparameter *a* (make-array 4 :element-type 'u64 :initial-element 0))
(define-entry main "main" ()
  (atomic-set-aref *a* 0)
  nil)
