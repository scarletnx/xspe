;; SPDX-License-Identifier: GPL-3.0-or-later
;; a let-bound view must not be reordered past an intervening array store
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 1))
(define-entry main "main" ()
  (let ((r (reverse *a*)))
    (setf (aref *a* 0) 100)
    (host-write-udec (reduce #'+ r :initial-value 0))
    (host-newline)))
