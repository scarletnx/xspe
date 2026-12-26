;;;; atomic_aref.lisp - relaxed atomic typed-array loads/stores (core:atomic-aref, core:atomic-set-aref).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies widths 8/16/32/64 (unsigned and signed), constant in-bounds indices (with pure and
;;;; impure values), left-to-right CL evaluation order (arr -> idx -> val), NIL return from
;;;; atomic-set-aref, local fixed arrays, and local VLAs.

(in-package :core)

(declaim (type (simple-array u8 (4)) *au8*))
(defparameter *au8* (make-array 4 :element-type 'u8 :initial-element 0))
(declaim (type (simple-array u16 (4)) *au16*))
(defparameter *au16* (make-array 4 :element-type 'u16 :initial-element 0))
(declaim (type (simple-array u32 (4)) *au32*))
(defparameter *au32* (make-array 4 :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u64 (4)) *au64*))
(defparameter *au64* (make-array 4 :element-type 'u64 :initial-element 0))

(declaim (type (simple-array s8 (4)) *as8*))
(defparameter *as8* (make-array 4 :element-type 's8 :initial-element 0))
(declaim (type (simple-array s16 (4)) *as16*))
(defparameter *as16* (make-array 4 :element-type 's16 :initial-element 0))
(declaim (type (simple-array s32 (4)) *as32*))
(defparameter *as32* (make-array 4 :element-type 's32 :initial-element 0))
(declaim (type (simple-array s64 (4)) *as64*))
(defparameter *as64* (make-array 4 :element-type 's64 :initial-element 0))

(declaim (type (simple-array u32 (4)) *oa* *ob*))
(defparameter *oa* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *ob* (make-array 4 :element-type 'u32 :initial-element 0))

(declaim (type u32 *seq* *trace*))
(defvar *seq* 0)
(defvar *trace* 0)

(defun log-step (tag)
  (declare (type u32 tag))
  (setq *seq* (+ *seq* 1))
  (setq *trace* (+ (* *trace* 10) tag))
  *seq*)

(defun pick-arr ()
  (log-step 1)
  (if (= *seq* 1) *oa* *ob*))

(defun next-idx ()
  (log-step 2)
  2)

(defun next-val ()
  (log-step 3)
  #xCAFE)

(defun local-check (n)
  (declare (type u16 n))
  (let ((fix (make-array 4 :element-type 'u16 :initial-element 0))
        (vla (make-array n :element-type 's32 :initial-element -7)))
    (atomic-set-aref fix 0 #xBEEF)
    (atomic-set-aref fix 3 #x1234)
    (atomic-set-aref vla (- n 1) -123456)
    (+ (atomic-aref fix 0) (atomic-aref fix 3) (atomic-aref vla 0) (atomic-aref vla (- n 1)))))

(define-entry main "main" ()
  ;; Constant in-bounds index with pure values across all 8 widths (u8..u64, s8..s64)
  (let ((r0 (if (atomic-set-aref *au8* 0 #xFE) 1 0))
        (r1 (if (atomic-set-aref *au16* 1 #xBEEF) 1 0))
        (r2 (if (atomic-set-aref *au32* 2 #xDEADBEEF) 1 0))
        (r3 (if (atomic-set-aref *au64* 3 #x0123456789ABCDEF) 1 0)))
    (declare (type u32 r0 r1 r2 r3))
    (host-write-string "ret-nil: ")
    (host-write-udec (+ r0 r1 r2 r3))
    (host-newline))
  (atomic-set-aref *as8* 0 -128)
  (atomic-set-aref *as16* 1 -32768)
  (atomic-set-aref *as32* 2 -2147483648)
  (atomic-set-aref *as64* 3 -9000000000000000000)

  (host-write-string "u: ")
  (host-write-hex (atomic-aref *au8* 0) 2) (host-write-string " ")
  (host-write-hex (atomic-aref *au16* 1) 4) (host-write-string " ")
  (host-write-hex (atomic-aref *au32* 2) 8) (host-write-string " ")
  (host-write-hex (atomic-aref *au64* 3) 16) (host-newline)

  (host-write-string "s: ")
  (host-write-dec (atomic-aref *as8* 0)) (host-write-string " ")
  (host-write-dec (atomic-aref *as16* 1)) (host-write-string " ")
  (host-write-dec (atomic-aref *as32* 2)) (host-write-string " ")
  (host-write-dec (atomic-aref *as64* 3)) (host-newline)

  ;; Constant in-bounds index with impure value (must emit no unused index temp)
  (setq *seq* 0 *trace* 0)
  (atomic-set-aref *au32* 0 (progn (log-step 4) #x11223344))
  (host-write-string "const-impure: ")
  (host-write-hex (atomic-aref *au32* 0) 8) (host-write-string " ")
  (host-write-udec *trace*) (host-newline)

  ;; Left-to-right evaluation order: arr -> idx -> val
  (setq *seq* 0 *trace* 0)
  (atomic-set-aref (pick-arr) (next-idx) (next-val))
  (host-write-string "order-fn: ")
  (host-write-udec *trace*) (host-write-string " ")
  (host-write-hex (atomic-aref *oa* 2) 4) (host-write-string " ")
  (host-write-hex (atomic-aref *ob* 2) 4) (host-newline)

  ;; Impure val mutating index var, and impure idx mutating value var
  (let ((i 0) (v 10))
    (declare (type u32 i v))
    (atomic-set-aref *oa* i (progn (setq i 1) 777))
    (atomic-set-aref *oa* (progn (setq v 20) 3) v)
    (host-write-string "order-var: ")
    (host-write-udec (atomic-aref *oa* 0)) (host-write-string " ")
    (host-write-udec (atomic-aref *oa* 1)) (host-write-string " ")
    (host-write-udec (atomic-aref *oa* 3)) (host-newline))

  ;; Local fixed array + local VLA
  (host-write-string "local: ")
  (host-write-dec (local-check 5)) (host-newline)
  nil)

#-ctil (main)
