;;;; prog.lisp - Altera/Intel Nios II R2/CDX program (evaluator & C99 lowered).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Computes Fibonacci(12) = 144 using mixed 32-bit R2 and 16-bit CDX instructions,
;;;; calls a PUSH.N/POP.N subroutine that uses BMU EXTRACT/MERGE and LDEX/STEX.

(in-package :isa.nios2)

(defvar *prog-cpu* (make-nios2))
(declaim (type nios2 *prog-cpu*))

(defmacro emit-n2-prog (base)
  (let ((bytes (nios2-assemble :r2
                '(;; SP = 0x6000; r2=0, r3=1, r4=11 (compute fib(12) = 144)
                  (ori    :b 27 :a 0 :imm16 #x6000)
                  (movi.n :a3 2 :imm7 0)                   ; r2 = 0
                  (movi.n :a3 3 :imm7 1)                   ; r3 = 1
                  (movi.n :a3 4 :imm7 11)                  ; r4 = 11
                  fib-loop
                  (add.n  :a3 2 :b3 3 :c3 5)               ; r5 = r2 + r3
                  (mov.n  :a 3 :b 2)                       ; r2 = r3
                  (mov.n  :a 5 :b 3)                       ; r3 = r5
                  (subi.n :a3 4 :b3 4 :imm3 0)             ; r4 -= 1
                  (bnez.n :a3 4 :imm7 fib-loop)
                  ;; Save r16 = 77 across CDX call, store fib(12) at 0x3000
                  (movi.n :a3 0 :imm7 77)
                  (ori    :b 6 :a 0 :imm16 #x3000)
                  (stw    :a 6 :b 3 :imm16 0)
                  (call   :imm26 transform)
                  (trap.n :imm5 0)
                  transform
                  (push.n :cs 1 :fp 0 :regrange 0 :imm4 0) ; save ra + r16
                  (movi.n :a3 0 :imm7 123)                 ; clobber r16
                  (ldex   :c 7 :a 6)                       ; r7 = fib(12) = 144
                  (muli   :b 8 :a 7 :imm16 3)              ; r8 = 432 (#x1B0)
                  (stex   :c 9 :b 8 :a 6)                  ; mem[0x3000] = 432, r9 = 1
                  (extract :b 10 :a 8 :msb 7 :lsb 4)       ; r10 = nibble 1 of #x1B0 = #xB (11)
                  (pop.n  :cs 1 :fp 0 :regrange 0 :imm4 0))
                #x1000)))
    `(progn
       ,@(loop for b in bytes for off from 0
               collect `(n2-store 8 (+ ,base ,off) ,b))
       ,(length bytes))))

(define-entry main "main" ()
  (let ((cpu *prog-cpu*))
    (declare (type nios2 cpu))
    (emit-n2-prog #x1000)
    (r2-start cpu #x1000)
    (let ((steps (r2-run cpu 200)))
      (declare (type (unsigned-byte 32) steps))
      (host-write-string "fib12=") (host-write-dec (aref (nios2-r cpu) 3))
      (host-write-string " scaled=") (host-write-dec (aref (nios2-r cpu) 8))
      (host-write-string " stex=") (host-write-dec (aref (nios2-r cpu) 9))
      (host-write-string " nib=") (host-write-dec (aref (nios2-r cpu) 10))
      (host-write-string " r16=") (host-write-dec (aref (nios2-r cpu) 16))
      (host-write-string " steps=") (host-write-dec steps)
      (host-write-string " exc=") (host-write-dec (nios2-exc cpu))
      (host-newline)))
  0)
