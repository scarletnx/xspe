;; SPDX-License-Identifier: GPL-3.0-or-later
;; an IF of four forms in lowered code: the fourth would be dropped
(in-package :core)
(defun pick (x)
  (declare (type (unsigned-byte 32) x))
  (if (= x 0) (host-write-dec 1) (host-write-dec 2) (host-newline)))
(define-entry main "main" () (pick 3))
