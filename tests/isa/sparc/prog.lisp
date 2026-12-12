;;;; prog.lisp - assembled SPARC v9 program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (sparc-assemble
    '((ori 0 10 8)                      ; %o0 = 10
      (ori 0 0 9)                       ; %o1 = 0 (accumulator)
      loop-sum
      (add 9 8 9)                       ; %o1 += %o0
      (subcci 8 1 8)                    ; %o0 -= 1, set CC
      (bicc 0 9 loop-sum)               ; BNE loop-sum
      (nop)                             ; delay slot
      ;; Call windowed helper to compute (sum * 3) via SAVE/MULX/RETURN
      (call scale3)
      (ori 0 3 10)                      ; delay slot: %o2 = 3
      ;; Store 64-bit result to memory, reload, POPC, and FP add (55 + 165 = 220)
      (sethi 8 1)                       ; %g1 = 0x2000
      (stwi 1 0 9)                      ; mem[0x2000] = 55
      (stwi 1 4 8)                      ; mem[0x2004] = 165
      (ldfi 1 0 0)                      ; %f0 = int32 55
      (ldfi 1 4 1)                      ; %f1 = int32 165
      (fitod 0 2)                       ; %f2:3 = 55.0d
      (fitod 1 4)                       ; %f4:5 = 165.0d
      (faddd 2 4 6)                     ; %f6:7 = 220.0d
      (fdtoi 6 8)                       ; %f8 = 220 (#xDC)
      (stfi 1 8 8)                      ; mem[0x2008] = 220
      (lduwi 1 8 11)                    ; %o3 = 220
      (popc 11 12)                      ; %o4 = popcnt(0xDC) = 5
      (bicc 1 8 done-prog)              ; BA,a done-prog
      scale3
      (savei 14 -128 14)                ; %i1 = sum(55), %i2 = 3
      (mulx 25 26 24)                   ; %i0 = 55 * 3 = 165
      (returni 31 8)                    ; return to %i7+8, restore window
      (nop)
      done-prog
      (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (26)) *prog*))

(defvar *cpu* (make-sparc))
(declaim (type sparc *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (sparc-store 32 (+ +org+ (* 4 i)) (aref *prog* i)))
    (sparc-reset-pc cpu +org+)
    (let ((n (sparc-run cpu (+ +org+ (* 4 (length *prog*))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (sparc-exc cpu))
      (host-newline))
    (host-write-string "o0=") (host-write-hex (sparc-rget cpu 8) 8)
    (host-write-string " o1=") (host-write-hex (sparc-rget cpu 9) 8)
    (host-write-string " o3=") (host-write-hex (sparc-rget cpu 11) 8)
    (host-write-string " o4=") (host-write-hex (sparc-rget cpu 12) 8)
    (host-newline)))

#-ctil (main)
