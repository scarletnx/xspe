;; SPDX-License-Identifier: GPL-3.0-or-later
;; impure :initial-value over a transformed sequence view must be refused
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 1))
(define-entry main "main" ()
  (host-write-udec (reduce #'+ (reverse *a*) :initial-value (progn (setf (aref *a* 0) 99) 0)))
  (host-newline))
