;;;; rv32prog.lisp - assembled RV32G program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(defconstant +org+ #x1000)

(defparameter *prog*
  (coerce (rv64-assemble
           '((addi 1 0 10)             ; x1 = 10
             (addi 2 0 0)              ; x2 = 0
             loop-sum
             (add 2 2 1)               ; x2 += x1
             (addi 1 1 -1)
             (bne 1 0 loop-sum)        ; x2 = 55
             (addi 3 0 3)
             (mul 4 2 3)               ; x4 = 165 (#xA5)
             (addi 5 0 #x200)
             (slli 5 5 4)              ; x5 = #x2000
             (sw 4 0 5)
             (amoadd.w 6 2 5 0 0)      ; x6 = 165, mem = 220
             (lw 7 0 5)                ; x7 = 220 (#xDC)
             (fcvt.s.w 1 7 0)          ; f1 = 220.0f
             (fcvt.w.s 8 1 0)          ; x8 = 220 (#xDC)
             (fence.i))
           +org+)
          '(simple-array (unsigned-byte 32) (*))))

(defvar *cpu* (make-rv64))
(declaim (type rv64 *cpu*))

(defun put-reg (r)
  (host-write-char 120)
  (host-write-dec r)
  (host-write-char 32)
  (host-write-hex (aref (rv64-x *cpu*) r) 8)
  (host-write-char 10))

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
      (put-reg 2)
      (put-reg 4)
      (put-reg 6)
      (put-reg 7)
      (put-reg 8))))
