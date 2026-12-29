;; SPDX-License-Identifier: GPL-3.0-or-later
;; unsupported keyword arguments in sequence view operators must be refused
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 2))
(defun ev (x) (declare (type u32 x)) (= (logand x 1) 0))
(define-entry main "main" ()
  (host-write-udec (reduce #'+ (remove-if #'ev *a* :count 1) :initial-value 0))
  (host-newline))
