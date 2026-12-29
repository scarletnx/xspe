;; SPDX-License-Identifier: GPL-3.0-or-later
;; map-into destination aliasing a reversed input view must be refused
(in-package :core)
(declaim (type (simple-array u32 (4)) *a*))
(defvar *a* (make-array 4 :element-type 'u32 :initial-element 0))
(define-entry main "main" ()
  (map-into *a* #'identity (reverse *a*))
  (host-write-udec (aref *a* 0))
  (host-newline))
