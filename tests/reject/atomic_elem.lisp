;; SPDX-License-Identifier: GPL-3.0-or-later
;; atomic-aref on a non-integer (single-float) array is refused
(in-package :core)
(declaim (type (simple-array single-float (4)) *f*))
(defparameter *f* (make-array 4 :element-type 'single-float :initial-element 0.0))
(define-entry main "main" ()
  (atomic-aref *f* 0)
  nil)
