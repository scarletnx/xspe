;; SPDX-License-Identifier: GPL-3.0-or-later
;; lowering: local arrays, (make-array N :element-type 'T :initial-element K) at run time (docs/lisp.md, "Local
;; arrays"): a constant N as a fixed array in the C block, an N known only at run time as a C99 variable-length
;; array, whose size bounds each index and LENGTH; elements written, read and summed, more of them in one expression
;; than there are registers; printed by the lowered program and by ctil --eval alike (tests/golden/lower_localarr.out)
(in-package :core)
(declaim (type (unsigned-byte 16) *n*))
(defvar *n* 0)

(defun fixed (x)
  "a fixed array of 8 bytes, 0 at first: two written, all summed"
  (declare (type (unsigned-byte 32) x))
  (let ((b (make-array 8 :element-type '(unsigned-byte 8))) (s 0))
    (declare (type (unsigned-byte 16) s))
    (setf (aref b 0) (logand x 255))
    (setf (aref b 7) 7)
    (dotimes (i 8) (setq s (+ s (aref b i))))
    s))

(defun vla-sum (n)
  "N elements of 3, each plus its index, summed: 3N + N(N-1)/2"
  (declare (type (unsigned-byte 16) n))
  (let ((v (make-array n :element-type '(unsigned-byte 32) :initial-element 3)) (s 0))
    (declare (type (unsigned-byte 64) s))
    (dotimes (i (length v)) (setf (aref v i) (+ (aref v i) i)))
    (dotimes (i (length v)) (setq s (+ s (aref v i))))
    s))

(defun vla-signed (n)
  "N signed elements of -2, the last set to 100: their sum"
  (declare (type (unsigned-byte 16) n))
  (let ((v (make-array n :element-type '(signed-byte 16) :initial-element -2)) (s 0))
    (declare (type (signed-byte 64) s))
    (setf (aref v (1- (length v))) 100)
    (dotimes (i (length v)) (setq s (+ s (aref v i))))
    s))

(defun show (n)
  (declare (type (unsigned-byte 16) n))
  (host-write-dec (vla-sum n)) (host-write-string " ") (host-write-dec (vla-signed n)) (host-newline))

(defmacro nested (op v i n)
  "V[I] OP (V[I+1] OP (... V[N])): each element waits until all those after it are done"
  (if (= i n) `(aref ,v ,i) `(wrap 32 (,op (aref ,v ,i) (nested ,op ,v ,(1+ i) ,n)))))

(defmacro nested128 (op v i n)
  "the same of 128-bit values, V[I+1] and V[I] the halves of each"
  (let ((x `(logior (ash (the (unsigned-byte 128) (aref ,v ,(1+ i))) 64) (aref ,v ,i))))
    (if (= i n) x `(wrap 128 (,op ,x (nested128 ,op ,v ,(1+ i) ,n))))))

(defun deep (x)
  "more values that wait for each other than a processor has registers"
  (declare (type (unsigned-byte 32) x))
  (let ((a (make-array 96 :element-type '(unsigned-byte 32))) (b (make-array 96 :element-type '(unsigned-byte 64))))
    (dotimes (i 96)
      (setq x (wrap 32 (+ (* x 1664525) 1013904223)))
      (setf (aref a i) x (aref b i) (* x #xFFFFFFFF)))
    (host-write-hex (nested - a 0 90) 8)
    (host-write-string " ")
    (let ((w (nested128 - b 0 60)))
      (declare (type (unsigned-byte 128) w))
      (host-write-hex (ldb (byte 64 64) w) 16)
      (host-write-hex (ldb (byte 64 0) w) 16))
    (host-newline)))

(define-entry main "main" ()
  (host-write-dec (fixed 5)) (host-newline)
  (host-write-dec (fixed 300)) (host-newline)
  (setq *n* 1) (show *n*)
  (setq *n* 10) (show *n*)
  (setq *n* 300) (show *n*)
  (setq *n* 16384) (show *n*)
  (deep 1)
  nil)
#-ctil (main)
