;;;; prog.lisp - assembled MicroBlaze program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (mb-assemble
    '((imm #x0001)
      (addik 10 0 #x2345)            ; r10 = #x00012345 (32-bit IMM latch)
      (addik 1 0 10)                 ; r1 = 10 (IMM latch cleared)
      (addik 2 0 0)                  ; r2 = 0
      loop-sum
      (addk 2 2 1)                   ; r2 += r1
      (addik 1 1 -1)                 ; r1 -= 1
      (bneid 1 loop-sum)             ; delay-slot branch
      (nop)
      (brlid 15 triple)              ; call triple, link r15 = PC(brlid)
      (addk 5 2 0)                   ; delay slot: r5 = 55
      (addik 4 0 #x2000)
      (swi 3 4 0)                    ; store 165
      (lwi 6 4 0)                    ; r6 = 165
      (flt 7 2)                      ; r7 = 55.0f
      (flt 8 6)                      ; r8 = 165.0f
      (fadd 9 7 8)                   ; r9 = 220.0f (#x435C0000)
      (fint 11 9)                    ; r11 = 220 (#xDC)
      (bri done)                     ; non-delay branch over subroutine
      triple
      (muli 3 5 3)                   ; r3 = 55 * 3 = 165
      (rtsd 15 8)                    ; return to r15 + 8
      (nop)
      done
      (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (22)) *prog*))

(defvar *cpu* (make-microblaze))
(declaim (type microblaze *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (mb-store 32 (+ +org+ (* 4 i)) (aref *prog* i)))
    (mb-reset-pc cpu +org+)
    (let ((n (mb-run cpu (+ +org+ (* 4 (length *prog*))) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (mb-exc cpu))
      (host-newline))
    (host-write-string "r2=") (host-write-hex (aref (mb-r cpu) 2) 8)
    (host-write-string " r3=") (host-write-hex (aref (mb-r cpu) 3) 8)
    (host-write-string " r9=") (host-write-hex (aref (mb-r cpu) 9) 8)
    (host-write-string " r10=") (host-write-hex (aref (mb-r cpu) 10) 8)
    (host-write-string " r11=") (host-write-hex (aref (mb-r cpu) 11) 8)
    (host-newline)))

#-ctil (main)
