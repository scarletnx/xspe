;;;; ldbplace.lisp - a byte of an integer as a place: its position known when it runs, a number, and in an array
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)

(declaim (type (simple-array (unsigned-byte 32) (4)) *lw-words*))
(defparameter *lw-words* (make-array 4 :element-type '(unsigned-byte 32) :initial-element #x11111111))

(defun lanes (v)
  "four lanes of 16 bits, each its number and the low bits of V"
  (declare (type u32 v))
  (let ((r #xFFFFFFFFFFFFFFFF))
    (declare (type u64 r))
    (dotimes (c 4) (setf (ldb (byte 16 (* 16 c)) r) (+ (* 256 c) (logand v 255))))
    r))

(define-entry main "main" ()
  (host-write-hex (lanes #x5A) 16) (host-newline)
  (let ((at 0) (w #x01234567))
    (declare (type u32 at w))
    ;; the position is asked once, before the value
    (setf (ldb (byte 4 (setq at (+ at 8))) w) (+ at 2))
    (host-write-hex w 8) (host-newline)
    (setf (ldb (byte 8 24) w) #xEE)
    (host-write-hex w 8) (host-newline)
    (dotimes (i 4) (setf (ldb (byte 8 (* 8 i)) (aref *lw-words* i)) #xC3))
    (dotimes (i 4) (host-write-hex (aref *lw-words* i) 8) (host-newline)))
  nil)

#-ctil (main)
