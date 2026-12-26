;;;; atomic_aref_trap.lisp - out-of-bounds atomic-aref traps cleanly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(declaim (type (simple-array u32 (4)) *a4*))
(defparameter *a4* (make-array 4 :element-type 'u32 :initial-element 9))

(declaim (notinline read-at show-ok))
(defun read-at (i)
  (declare (type u32 i))
  (atomic-aref *a4* i))

(defun show-ok (v)
  (declare (type u32 v))
  (host-write-string "in-bounds: ")
  (host-write-udec v)
  (host-newline)
  nil)

(define-entry main "main" ()
  (show-ok (read-at 3))
  (show-ok (read-at 4))
  nil)
