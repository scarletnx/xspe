;;;; rv128prog.lisp - assembled RV128G program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(defconstant +org+ #x1000)

(defparameter *prog*
  (coerce (rv64-assemble
           '((addi 1 0 1)
             (slli 2 1 80)             ; x2 = 1 << 80
             (addi 3 0 #x55)
             (add 4 2 3)               ; x4 = (1 << 80) + #x55
             (addi 5 0 #x200)
             (slli 5 5 4)              ; x5 = #x2000
             (sq 4 0 5)                ; store 128-bit x4 at #x2000
             (lq 6 0 5)                ; load 128-bit back into x6
             (mulhu 7 2 2)             ; (1<<80)*(1<<80) >> 128 = 1<<32
             (addi 8 0 12)
             (addi 9 0 5)
             (muld 10 8 9)             ; x10 = 60
             (addid 11 10 4)           ; x11 = 64
             (fence.i))
           +org+)
          '(simple-array (unsigned-byte 32) (*))))

(defvar *cpu* (make-rv64))
(declaim (type rv64 *cpu*))

(defun put-reg128 (r)
  (let ((v (aref (rv64-x *cpu*) r)))
    (host-write-char 120)
    (host-write-dec r)
    (host-write-char 32)
    (host-write-hex (wrap 64 (ash v -64)) 16)
    (host-write-hex (wrap 64 v) 16)
    (host-write-char 10)))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (rv-store 32 (+ +org+ (* i 4)) (aref *prog* i)))
    (setf (rv64-pc cpu) +org+)
    (let ((n (rv64-run cpu (+ +org+ (* 4 (length *prog*))) 1000)))
      (host-write-dec n)
      (host-write-char 32)
      (host-write-dec (rv64-exc cpu))
      (host-write-char 10)
      (put-reg128 6)
      (put-reg128 7)
      (put-reg128 10)
      (put-reg128 11))))
