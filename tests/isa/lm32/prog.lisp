;;;; prog.lisp - assembled LatticeMico32 program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (lm32-assemble
    '((mvi 1 10)                        ; r1 = 10
      (mvi 2 0)                         ; r2 = 0 (sum)
      loop-sum
      (add 2 2 1)                       ; r2 += r1
      (addi 1 1 -1)                     ; r1 -= 1
      (bne 1 0 loop-sum)                ; loop while r1 != 0 -> r2 = 55 (#x37)
      ;; Call helper to compute (sum * 3) + (sum / 5) + (sum % 5)
      (calli calc)
      (mvi 5 #x2000)
      (sw 5 0 3)                        ; mem[0x2000] = 176 (#xB0)
      (lw 4 5 0)
      (rcsr 6 5)                        ; CC cycle counter
      (bi done-prog)
      calc
      (muli 3 2 3)                      ; 165
      (mvi 7 5)
      (divu 8 2 7)                      ; 11
      (modu 9 2 7)                      ; 0
      (add 3 3 8)                       ; 176
      (add 3 3 9)
      (ret)
      done-prog
      (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (19)) *prog*))

(defvar *cpu* (make-lm32))
(declaim (type lm32 *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (lm32-store 32 (+ +org+ (* 4 i)) (aref *prog* i)))
    (lm32-reset-pc cpu +org+)
    (let ((n (lm32-run cpu (+ +org+ (* 4 (length *prog*))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (lm32-exc cpu))
      (host-newline))
    (host-write-string "r2=") (host-write-hex (aref (lm32-r cpu) 2) 8)
    (host-write-string " r4=") (host-write-hex (aref (lm32-r cpu) 4) 8)
    (host-write-string " cc=") (host-write-dec (aref (lm32-r cpu) 6))
    (host-newline)))

#-ctil (main)
