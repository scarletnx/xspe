;; SPDX-License-Identifier: GPL-3.0-or-later
;; non-constant :from-end must be refused instead of folding to T
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 1))
(defvar *flag* nil)
(define-entry main "main" ()
  (host-write-udec (reduce #'+ *a* :from-end *flag* :initial-value 0))
  (host-newline))
