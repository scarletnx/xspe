;; SPDX-License-Identifier: GPL-3.0-or-later
;; a parallel let view binding must not be captured by a sibling binding
(in-package :core)
(declaim (type (simple-array u32 (4)) *a* *b*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 1))
(defvar *b* (make-array 4 :element-type 'u32 :initial-element 2))
(defun f (a b)
  (declare (type (simple-array u32 (4)) a b))
  (let ((r (reverse a)) (a b))
    (+ (reduce #'+ r :initial-value 0) (aref a 0))))
(define-entry main "main" ()
  (host-write-udec (f *a* *b*))
  (host-newline))
