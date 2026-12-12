;;;; prog.lisp - assembled OpenRISC 1000 program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (or1k-assemble
    '((l.addi 1 0 10) (l.addi 2 0 0)
      loop-sum
      (l.add 2 2 1)
      (l.addi 1 1 -1)
      (l.sfne 1 0)
      (l.bf loop-sum)
      (l.nop)                                ; branch delay slot
      ;; Store sum (55) to memory, load back, multiply-accumulate, FP add
      (l.ori 3 0 #x2000)
      (l.sw 0 3 2)
      (l.lwz 4 0 3)
      (l.maci 4 3)                           ; MAC = 165
      (l.macrc 5)                            ; r5 = 165
      (lf.itof.s 6 4)                        ; 55.0f
      (lf.itof.s 7 5)                        ; 165.0f
      (lf.add.s 8 6 7)                       ; 220.0f
      (lf.ftoi.s 9 8)                        ; 220 (#xDC)
      (l.nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (17)) *prog*))

(defvar *cpu* (make-or1k))
(declaim (type or1k *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (or1k-store 32 (+ +org+ (* 4 i)) (aref *prog* i)))
    (or1k-reset-pc cpu +org+)
    (let ((n (or1k-run cpu (+ +org+ (* 4 (length *prog*))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (or1k-exc cpu))
      (host-newline))
    (host-write-string "r2=") (host-write-hex (aref (or1k-r cpu) 2) 8)
    (host-write-string " r5=") (host-write-hex (aref (or1k-r cpu) 5) 8)
    (host-write-string " r8=") (host-write-hex (aref (or1k-r cpu) 8) 8)
    (host-write-string " r9=") (host-write-hex (aref (or1k-r cpu) 9) 8)
    (host-newline)))

#-ctil (main)
