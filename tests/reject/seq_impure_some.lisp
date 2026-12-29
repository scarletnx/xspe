;; SPDX-License-Identifier: GPL-3.0-or-later
;; short-circuiting consumers (some/every/find-if/position-if) must refuse impure map stages
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 1))
(declaim (type u32 *k*))
(defvar *k* 0)
(define-entry main "main" ()
  (host-write-udec
    (if (some (lambda (x) (> x 5))
              (map 'vector (lambda (x) (declare (type u32 x)) (setq *k* (wrap 32 (+ *k* 1))) x) *a*))
        1 0))
  (host-newline))
