;;;; atomic_aref_cbc.lisp - ctil --cbc lowering test for core:atomic-aref and core:atomic-set-aref.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies widths 8/16/32/64 (unsigned & signed) and that atomic-set-aref returns NIL (0)
;;;; rather than the stored value in CBC lowering.

(defpackage :cbc.atomic.test
  (:use :cl :core))

(in-package :cbc.atomic.test)

(defparameter *u8a* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *u16a* (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *u32a* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *u64a* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *s8a* (make-array 4 :element-type '(signed-byte 8) :initial-element 0))
(defparameter *s16a* (make-array 4 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *s32a* (make-array 4 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *s64a* (make-array 4 :element-type '(signed-byte 64) :initial-element 0))

(define-entry main "main" ()
  (let ((ret-err 0))
    ;; atomic-set-aref must return NIL (0), NOT the stored value
    (when (atomic-set-aref *u8a* 0 200) (setq ret-err (+ ret-err 1)))
    (when (atomic-set-aref *u16a* 1 50000) (setq ret-err (+ ret-err 2)))
    (when (atomic-set-aref *u32a* 2 100000) (setq ret-err (+ ret-err 4)))
    (when (atomic-set-aref *u64a* 3 200000) (setq ret-err (+ ret-err 8)))
    (when (atomic-set-aref *s8a* 0 -100) (setq ret-err (+ ret-err 16)))
    (when (atomic-set-aref *s16a* 1 -20000) (setq ret-err (+ ret-err 32)))
    (when (atomic-set-aref *s32a* 2 -50000) (setq ret-err (+ ret-err 64)))
    (when (atomic-set-aref *s64a* 3 -80000) (setq ret-err (+ ret-err 128)))
    (if (/= ret-err 0)
        (+ 1000000 ret-err)
        (+ (atomic-aref *u8a* 0)
           (atomic-aref *u16a* 1)
           (atomic-aref *u32a* 2)
           (atomic-aref *u64a* 3)
           (atomic-aref *s8a* 0)
           (atomic-aref *s16a* 1)
           (atomic-aref *s32a* 2)
           (atomic-aref *s64a* 3)))))
