;;;; prog.lisp - assembled Axis CRISv32 program evaluated and lowered to C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(defconstant +org+ #x1000)
(defparameter *prog*
  (coerce
   (cris-assemble
    '(;; Sum 1..10 in r1 using branch with active delay slot
      (moveq 10 0)
      (moveq 0 1)
      loop-sum
      (add-r 2 0 1)          ; r1 += r0
      (subq 1 0)             ; r0 -= 1
      (bne loop-sum)
      (nop)                  ; delay slot (r1 = 55)
      ;; Multiply 7 * 9 -> r2 = 63, MOF = 0
      (moveq 7 2)
      (moveq 9 3)
      (muls 2 3 2)           ; r2 = 63
      ;; Byte-swap 0x01020304 via swapwb
      (move-m 2 1 15 4) (:u32 #x01020304)
      (swapwb 4)             ; r4 = #x04030201
      ;; Save r0..r2 via movem-rm at #x3000, call subroutine to double r1
      (move-m 2 1 15 14) (:u32 #x3000)
      (movem-rm 1 2 14)      ; stores r0,r1,r2; sp = #x300C
      (bsr dbl)
      (nop)                  ; r1 = 110
      ;; Reload saved r1 into r5 via ACR + addoq
      (move-m 2 1 15 6) (:u32 #x3000)
      (addoq 4 6)            ; ACR (r15) = #x3004
      (move-m 2 0 15 5)      ; r5 = mem[#x3004] = 55
      (ba done)
      (nop)
      dbl
      (lslq 1 1)
      (ret)
      (nop)
      done
      (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (32)) *prog*))

(defvar *cpu* (make-cris))
(declaim (type cris *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (with-isa (cris) (set-mem 16 (wrap 32 (+ +org+ (ash i 1))) (aref *prog* i))))
    (setf (cris-pc cpu) +org+ (cris-exc cpu) 0 (cris-delay-active cpu) 0)
    (let ((n (cris-run cpu (wrap 32 (+ +org+ (ash (length *prog*) 1))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (cris-exc cpu))
      (host-newline))
    (host-write-string "r1=") (host-write-dec (aref (cris-r cpu) 1))
    (host-write-string " r2=") (host-write-dec (aref (cris-r cpu) 2))
    (host-write-string " r4=") (host-write-hex (aref (cris-r cpu) 4) 8)
    (host-write-string " r5=") (host-write-dec (aref (cris-r cpu) 5))
    (host-write-string " sp=") (host-write-hex (aref (cris-r cpu) 14) 4)
    (host-newline)))

#-ctil (main)
