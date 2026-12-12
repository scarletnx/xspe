;;;; prog.lisp - assembled M32R2 program evaluated and lowered to C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m32r)

(defconstant +org+ #x1000)
(defparameter *prog*
  (coerce
   (m32r-assemble
    '(;; Set up stack pointer SP = #x4000
      (ldi16 15 #x4000)
      ;; Sum 1..10 in r1 using loop + parallel packet + bnez
      (ldi 0 10) (ldi 1 0)
      (:align)
      loop-sum
      (:par (add 1 0) (addi 0 -1))            ; r1 += r0 || r0 -= 1 (r1 = 55)
      (bnez 0 loop-sum)
      ;; Push r1 onto stack, call helper to double r1, pop saved r1 into r2
      (push 1)
      (bl.s dbl)
      (:align)
      (pop 2)                                 ; r1 = 110, r2 = 55
      ;; DSP 56-bit dot product: 3*4 + 5*7 = 47 in a0 [47:16]
      (seth 3 #x0003) (or3 3 3 #x0005)
      (seth 4 #x0004) (or3 4 4 #x0007)
      (mulhi-a 3 4 0)
      (maclo-a 3 4 0)
      (mvfacmi-a 5 0)                         ; r5 = 47
      ;; Store word at #x3000, toggle bit 0 via bset/bclr, test lock/unlock
      (ldi16 6 #x3000)
      (st 1 6)
      (bset 0 6 3)                            ; byte[#x3003] |= #x80
      (lock 7 6)                              ; r7 = 110 | #x80 = #xEE
      (addi 7 1)                              ; r7 = #xEF
      (unlock 7 6)
      (ld 8 6)                                ; r8 = #xEF
      (bra.s done)
      (:align)
      dbl
      (slli 1 1)
      (jmp 14)
      (:align)
      done
      (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (39)) *prog*))

(defvar *cpu* (make-m32r))
(declaim (type m32r *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (with-isa (m32r) (set-mem 16 (wrap 32 (+ +org+ (ash i 1))) (aref *prog* i))))
    (setf (m32r-pc cpu) +org+ (m32r-exc cpu) 0)
    (let ((n (m32r-run cpu (wrap 32 (+ +org+ (ash (length *prog*) 1))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (m32r-exc cpu))
      (host-newline))
    (host-write-string "r1=") (host-write-dec (aref (m32r-r cpu) 1))
    (host-write-string " r2=") (host-write-dec (aref (m32r-r cpu) 2))
    (host-write-string " r5=") (host-write-dec (aref (m32r-r cpu) 5))
    (host-write-string " r8=") (host-write-hex (aref (m32r-r cpu) 8) 4)
    (host-write-string " sp=") (host-write-hex (aref (m32r-r cpu) 15) 4)
    (host-newline)))

#-ctil (main)
