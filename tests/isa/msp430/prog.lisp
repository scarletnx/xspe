;;;; prog.lisp - assembled TI MSP430X program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(defconstant +org+ #x1000)
(defparameter *prog*
  (coerce
   (msp430-assemble
    '((mov 0 0 0 3 1) #x3000            ; SP = 0x3000
      (mov 0 0 0 3 4) 10                ; R4 = 10 (loop counter)
      (mov 3 0 0 0 5)                   ; R5 = 0 (sum)
      loop-sum
      (add 4 0 0 0 5)                   ; R5 += R4
      (sub 3 0 0 1 4)                   ; R4 -= 1
      (jnz loop-sum)                    ; repeat until R4 == 0 (R5 = 55 = #x37)
      ;; Call subroutine to triple R5 using MSP430X PUSHM/POPM + RLAM
      (call 3 0) (word triple)
      ;; Store result to memory, reload, and do BCD DADD (0x0055 + 0x0165 = 0x0220)
      (mov 5 1 0 0 2) #x2000            ; mov R5, &0x2000
      (mov 2 0 0 1 6) #x2000            ; mov &0x2000, R6 (= 165 = #xA5)
      (mov 0 0 0 3 7) #x0055
      (mov 0 0 0 3 8) #x0165
      (bic 3 0 0 1 2)                   ; clear C
      (dadd 8 0 0 0 7)                  ; R7 = 0x0220 (BCD)
      (jmp done-prog)
      triple
      (pushm 1 0 9)                     ; pushm.w #1, R9
      (mov 5 0 0 0 9)                   ; R9 = 55
      (rlam 0 1 5)                      ; R5 = 110
      (add 9 0 0 0 5)                   ; R5 = 165
      (popm 1 0 9)                      ; popm.w #1, R9
      (ret)
      done-prog
      (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (28)) *prog*))

(defvar *cpu* (make-msp430))
(declaim (type msp430 *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (msp430-store 16 (+ +org+ (* 2 i)) (aref *prog* i)))
    (msp430-reset-pc cpu +org+)
    (let ((n (msp430-run cpu (+ +org+ (* 2 (length *prog*))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (msp430-exc cpu))
      (host-newline))
    (host-write-string "r5=") (host-write-hex (msp430-rget cpu 5) 5)
    (host-write-string " r6=") (host-write-hex (msp430-rget cpu 6) 5)
    (host-write-string " r7=") (host-write-hex (msp430-rget cpu 7) 5)
    (host-newline)))

#-ctil (main)
