;; SPDX-License-Identifier: GPL-3.0-or-later
;; bare find-if outside or/if/not must be refused because NIL has no integer representation
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 2))
(define-entry main "main" ()
  (host-write-udec (find-if (lambda (x) (> x 5)) *a*))
  (host-newline))
