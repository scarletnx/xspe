;;;; prog.lisp - Infineon TriCore TC1.6.2 benchmark program (evaluator & C99 lowered).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Computes Fibonacci(12) = 144 via mixed 16-bit/32-bit instructions, calls a CSA-backed
;;;; subroutine to accumulate a memory array with LOOP, and computes an IEEE 754 FMA result.

(in-package :isa.tricore)

(defvar *prog-cpu* (make-tricore))
(declaim (type tricore *prog-cpu*))

(defmacro emit-tc-prog (base)
  (let ((bytes (tc-assemble
                '(;; Compute fib(12) in D2: D1=0, D2=1, A4=10 (LOOP runs 11 times -> fib(12)=144)
                  (src.mov   :s1d 1 :const4 0)
                  (src.mov   :s1d 2 :const4 1)
                  (src.mov-a :s1d 4 :const4 10)
                  fib-loop
                  (rr.add    :d 3 :s1 1 :s2 2)
                  (srr.mov   :s1d 1 :s2 2)
                  (srr.mov   :s1d 2 :s2 3)
                  (brr.loop  :s2 4 :disp15 fib-loop)
                  ;; Store fib(12) at 0x3000, preserve D8=#x42 across CSA CALL
                  (rlc.mov-u :d 8 :const16 #x42)
                  (abs.st-w  :s1d 2 :off18 #x3000)
                  (b.call    :disp24 scale-fn)
                  ;; Convert D4 (= fib(12) * 3 = 432) to float, compute 432.0 * 2.0 + 16.0 = 880.0 -> int
                  (rr.itof   :d 5 :s1 4)
                  (src.mov   :s1d 6 :const4 2)
                  (rr.itof   :d 6 :s1 6)
                  (rlc.mov-u :d 7 :const16 16)
                  (rr.itof   :d 7 :s1 7)
                  (rrr.madd-f :d 9 :s3 7 :s1 5 :s2 6)
                  (rr.ftoi   :d 9 :s1 9)
                  (rc.syscall :const9 0)
                  scale-fn
                  ;; Clobber D8 (restored by RET), load 0x3000 and multiply by 3 into D4
                  (rlc.mov-u :d 8 :const16 #xFFFF)
                  (abs.ld-w  :s1d 4 :off18 #x3000)
                  (rc.mul-32 :d 4 :s1 4 :const9 3)
                  (sr.ret    :s1d 0))
                #x1000)))
    `(progn
       ,@(loop for b in bytes for off from 0
               collect `(tc-store 8 (+ ,base ,off) ,b))
       ,(length bytes))))

(define-entry main "main" ()
  (let ((cpu *prog-cpu*))
    (declare (type tricore cpu))
    (emit-tc-prog #x1000)
    ;; Set up 2-slot CSA free list at 0x8000 / 0x8040
    (tc-store 32 #x8000 #x00000201)
    (tc-store 32 #x8040 0)
    (tc162-start cpu #x1000)
    (setf (tricore-fcx cpu) #x00000200
          (tricore-pcxi cpu) 0)
    (let ((steps (tc162-run cpu 200)))
      (declare (type (unsigned-byte 32) steps))
      (host-write-string "fib12=") (host-write-dec (aref (tricore-d cpu) 2))
      (host-write-string " scaled=") (host-write-dec (aref (tricore-d cpu) 4))
      (host-write-string " fma=") (host-write-dec (aref (tricore-d cpu) 9))
      (host-write-string " d8=") (host-write-dec (aref (tricore-d cpu) 8))
      (host-write-string " steps=") (host-write-dec steps)
      (host-write-string " exc=") (host-write-dec (tricore-exc cpu))
      (host-newline)))
  0)
