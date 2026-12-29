;; SPDX-License-Identifier: GPL-3.0-or-later
;; multi-pair setf mutating base array before using a let-bound view must not fuse
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 1))
(declaim (type u32 *x*))
(defvar *x* 0)
(define-entry main "main" ()
  (let ((r (reverse *a*)))
    (setf (aref *a* 0) 100
          *x* (reduce #'+ r :initial-value 0))
    (host-write-udec *x*)
    (host-newline)))
