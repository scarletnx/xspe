;;;; prog.lisp - assembled Zilog eZ80 24-bit ADL program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ez80)

(defconstant +org+ #x010000)
(defparameter *prog*
  (coerce
   (ez80-assemble
    '((ld sp #x01F000)
      (ld ix #x020000)
      (ld b 10)
      (ld hl 0)
      loop-sum
      (ld de 0)
      (ld e b)
      (add hl de)                ; HL += B (sum 1..10 = 55 = #x37)
      (djnz loop-sum)
      (ld (ix 0) hl)             ; store 24-bit 55 at #x020000
      (call triple-hl)           ; HL = 55 * 3 = 165 (#xA5)
      (lea bc (ix+ 16))          ; BC = #x020010
      (ld de #x000C0D)           ; D=12, E=13
      (mlt de)                   ; DE = 12 * 13 = 156 (#x9C)
      (add hl de)                ; HL = 165 + 156 = 321 (#x141)
      (jp done)
      triple-hl
      (ld d l)                   ; D = 55
      (ld e 3)                   ; E = 3
      (mlt de)                   ; DE = 165
      (ex de hl)                 ; HL = 165
      (ret)
      done
      (nop))
    +org+ :adl 1)
   'vector))
(declaim (type (simple-array (unsigned-byte 8) (52)) *prog*))

(defvar *cpu* (make-ez80))
(declaim (type ez80 *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (mem-write 8 (+ +org+ i) (aref *prog* i) :le))
    (ez80-reset cpu +org+)
    (let ((n (ez80-run cpu (+ +org+ (length *prog*)) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (ez80-exc cpu))
      (host-newline))
    (host-write-string "hl=") (host-write-hex (ez80-hl cpu) 6)
    (host-write-string " bc=") (host-write-hex (ez80-bc cpu) 6)
    (host-write-string " de=") (host-write-hex (ez80-de cpu) 6)
    (host-newline)))

#-ctil (main)
