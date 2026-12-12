;;;; prog.lisp - Assembled Sunplus S+core 7 program (evaluated and lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defconstant +org+ #x1000)
(defparameter *prog*
  (coerce
   (score-assemble
    '(;; Sum 1..10 = 55 using hardware loop counter SR0 (CNT) + bcnz
      (ldi 4 0)           ; sum = 0
      (ldi 5 1)           ; i = 1
      (ldi 6 9)           ; CNT = 9 (10 iterations)
      (mtsr 6 0)
      sum-loop
      (add16 4 5)         ; sum += i (16-bit)
      (addei16 5 0)       ; i += 1 (16-bit)
      (bcnz sum-loop)
      ;; PCE parallel swap of r7=77 and r8=88
      (ldiu16 7 77)
      (ldiu16 8 88)
      (pce (mv16 7 8) (mv16 8 7))
      ;; MAC: 6*7 + 8*9 = 42 + 72 = 114
      (ldiu16 9 6)
      (ldiu16 10 7)
      (mul 9 10)
      (ldiu16 11 8)
      (ldiu16 12 9)
      (mad 11 12)
      (mfce 13 0 1)
      ;; Atomic alw/asw increment at #x2000 (initial 50 -> 65)
      (ldi 14 #x2000)
      (alw 15 14)
      (addi 15 15)
      (asw 15 14)
      (lw 16 14 0))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (36)) *prog*))

(defvar *cpu* (make-score))
(declaim (type score *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (with-isa (score32)
      (set-mem 32 #x2000 50)
      (dotimes (i (length *prog*))
        (set-mem 16 (+ +org+ (ash i 1)) (aref *prog* i))))
    (setf (score-pc cpu) +org+ (score-exc cpu) 0 (score-halted cpu) 0)
    (let ((n (score-run cpu (+ +org+ (ash (length *prog*) 1)) 200)))
      (host-write-string "steps ") (host-write-dec n)
      (host-write-string " exc ") (host-write-dec (score-exc cpu))
      (host-newline))
    (host-write-string "sum=") (host-write-dec (score-r-read cpu 4))
    (host-write-string " swap=") (host-write-dec (score-r-read cpu 7))
    (host-write-string ":") (host-write-dec (score-r-read cpu 8))
    (host-write-string " mac=") (host-write-dec (score-r-read cpu 13))
    (host-write-string " atomic=") (host-write-dec (score-r-read cpu 16))
    (host-newline)))

#-ctil (main)
