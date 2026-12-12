;;;; prog.lisp - assembled AVR program run by interpreter (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(defconstant +org+ #x100)
(defparameter *prog*
  (coerce
   (avr-assemble
    '((ldi 16 #xFF) (out #x3D 16) (ldi 16 #x08) (out #x3E 16) ; SP = #x08FF
      ;; Sum 1..10 in r18 using loop + BRNE
      (ldi 17 10) (clr 18)
      loop-sum (add 18 17) (dec 17) (brne loop-sum)           ; r18 = 55 (#x37)
      ;; Multiply 7 * 9 -> r1:r0 = 63 (#x003F), store to SRAM via X+
      (ldi 19 7) (ldi 20 9) (mul 19 20)
      (ldi 26 #x00) (ldi 27 #x02)                             ; X = #x0200
      (st-x+ 0) (st-x+ 1) (st-x+ 18)
      ;; Read back with Y displacement and call subroutine to double it
      (ldi 28 #x00) (ldi 29 #x02)                             ; Y = #x0200
      (ldd 21 1 0) (ldd 22 1 2)                               ; r21 = 63, r22 = 55
      (rcall dbl)                                             ; r22 = 110 (#x6E)
      ;; Skip 2-word JMP when r21 == 63
      (ldi 23 63) (cpse 21 23) (jmp #x1FFF)
      ;; XMEGA atomic XCH at Z = #x0202
      (ldi 30 #x02) (ldi 31 #x02)                             ; Z = #x0202
      (ldi 24 #x99) (xch 24)                                  ; r24 = 55, mem[#x0202] = #x99
      (rjmp done)
      dbl (lsl 22) (ret)
      done (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (34)) *prog*))

(defvar *cpu* (make-avr))
(declaim (type avr *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (avr-flash-write16 (+ +org+ i) (aref *prog* i)))
    (setf (avr-pc cpu) +org+ (avr-exc cpu) 0)
    (let ((n (avr-run cpu (+ +org+ (length *prog*)) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (avr-exc cpu))
      (host-newline))
    (host-write-string "r0=") (host-write-hex (aref (avr-r cpu) 0) 2)
    (host-write-string " r18=") (host-write-hex (aref (avr-r cpu) 18) 2)
    (host-write-string " r21=") (host-write-hex (aref (avr-r cpu) 21) 2)
    (host-write-string " r22=") (host-write-hex (aref (avr-r cpu) 22) 2)
    (host-write-string " r24=") (host-write-hex (aref (avr-r cpu) 24) 2)
    (host-write-string " mem202=") (host-write-hex (avr-data-read cpu #x0202) 2)
    (host-write-string " sp=") (host-write-hex (avr-sp cpu) 4)
    (host-newline)))

#-ctil (main)
