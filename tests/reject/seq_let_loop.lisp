;; SPDX-License-Identifier: GPL-3.0-or-later
;; a let-bound view must not be substituted into a loop or capture an inner loop variable
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 1))
(define-entry main "main" ()
  (let ((i 2) (s 0))
    (let ((r (subseq *a* i)))
      (dotimes (i 1)
        (setq s (reduce #'+ r :initial-value 0))))
    (host-write-udec s)
    (host-newline)))
