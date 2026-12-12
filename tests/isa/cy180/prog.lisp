;;;; prog.lisp - assembled CDC Cyber 180 Virtual State program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy180)

(defconstant +org+ #x10000)

(defparameter *prog*
  (coerce
   (cy180-assemble
    '((entp 1 10)                       ; X1 = 10
      (entp 2 0)                        ; X2 = 0 (sum)
      (entp 3 1)                        ; X3 = 1
      loop-sum
      (addx 2 1)                        ; X2 += X1
      (subx 1 3)                        ; X1 -= 1
      (bnz 1 loop-sum)                  ; loop -> X2 = 55
      (call 14 triple)                  ; X4 = 165 via subroutine
      (mkpva 4 1 0)                     ; A4 = PVA(ring=1, seg=0, off=0)
      (addai 4 4 #x4000)                ; A4.off = 0x4000
      (sxd 4 4 0)                       ; mem[0x4000] = 165
      (lxd 5 4 0)                       ; X5 = 165
      (cvtif 6 2)                       ; X6 = 55.0
      (cvtif 7 5)                       ; X7 = 165.0
      (addfl 6 7)                       ; X6 = 220.0
      (cvtfi 8 6)                       ; X8 = 220
      (halt)
      triple
      (cpx 4 2)                         ; X4 = X2 (55)
      (entp 9 3)                        ; X9 = 3
      (mulx 4 9)                        ; X4 = 165
      (ret 14))
    +org+)
   'vector))

(declaim (type (simple-array (unsigned-byte 16) (26)) *prog*))

(defvar *cpu* (make-cy180))
(declaim (type cy180 *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (with-isa (cy180)
        (set-mem 16 (+ +org+ (* 2 i)) (aref *prog* i))))
    (cy180-reset cpu (cy180-make-pva 1 0 +org+) 1)
    (let ((n (cy180-run cpu 0 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (cy180-exc cpu))
      (host-newline))
    (host-write-string "x2=") (host-write-dec (aref (cy180-x cpu) 2))
    (host-write-string " x5=") (host-write-dec (aref (cy180-x cpu) 5))
    (host-write-string " x8=") (host-write-dec (aref (cy180-x cpu) 8))
    (host-newline)))

#-ctil (main)
