;;;; prog.lisp - assembled NEC V810 / VUE program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (v810-assemble
    '((movi 10 1)                       ; 1h: r1 = 10
      (movi 0 2)                        ; 1h: r2 = 0 (sum)
      loop-sum
      (add 1 2)                         ; 1h: r2 += r1
      (add5 -1 1)                       ; 1h: r1 -= 1
      (bne loop-sum)                    ; 1h: loop -> r2 = 55 (#x37)
      ;; Call helper to triple via VUE MPYHW, then FP add (55.0 + 165.0 = 220.0 -> 220 #xDC)
      (jal triple)                      ; 2h
      (movea #x2000 0 4)                ; 2h: r4 = 0x2000
      (stw 3 0 4)                       ; 2h: mem[0x2000] = 165 (#xA5)
      (ldw 0 4 5)                       ; 2h: r5 = 165
      (cvt.ws 2 6)                      ; 2h: 55.0f
      (cvt.ws 5 7)                      ; 2h: 165.0f
      (addf.s 7 6)                      ; 2h: 220.0f
      (trnc.sw 6 8)                     ; 2h: 220 (#xDC)
      (br done-prog)                    ; 1h
      triple
      (mov 2 3)                         ; 1h: r3 = 55
      (movi 3 9)                        ; 1h: r9 = 3
      (mpyhw 9 3)                       ; 2h: r3 = 165
      (jmp 31)                          ; 1h: return
      done-prog
      (nop))                            ; 1h -> total = 26 halfwords
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (28)) *prog*))

(defvar *cpu* (make-v810))
(declaim (type v810 *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (v810-store 16 (+ +org+ (* 2 i)) (aref *prog* i)))
    (v810-reset-pc cpu +org+)
    (let ((n (v810-run cpu (+ +org+ (* 2 (length *prog*))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (v810-exc cpu))
      (host-newline))
    (host-write-string "r2=") (host-write-hex (aref (v810-r cpu) 2) 8)
    (host-write-string " r5=") (host-write-hex (aref (v810-r cpu) 5) 8)
    (host-write-string " r8=") (host-write-hex (aref (v810-r cpu) 8) 8)
    (host-newline)))

#-ctil (main)
