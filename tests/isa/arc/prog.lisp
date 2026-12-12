;;;; prog.lisp - mixed 16/32-bit ARC program (evaluated and lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

(defconstant +org+ #x10000)

(defparameter *prog*
  (coerce
   (append
    ;; +0  (4B): mov r60, 10        (LP_COUNT = 10)
    (arc-asm 'mov-ri '(60 10))
    ;; +4  (2B): mov_s r0, 0        (sum = 0)
    (arc-asm 'mov_s-ri '(0 0))
    ;; +6  (2B): mov_s r1, 1        (i = 1)
    (arc-asm 'mov_s-ri '(1 1))
    ;; +8  (4B): lp +8              (lp_start = +12, lp_end = +16)
    (arc-asm 'lp-i-2 '(8))
    ;; +12 (2B): add_s r0, r0, r1   (sum += i)
    (arc-asm 'add_s-rrr '(0 0 1))
    ;; +14 (2B): add_s r1, r1, 1    (i += 1) -> after 10 iters, r0 = 55 (#x37)
    (arc-asm 'add_s-rri '(1 1 1))
    ;; +16 (4B): bl.d +24           (PCL=+16, target=+40; delay slot at +20; blink=+24)
    (arc-asm 'bl-i '(24) :dd 1)
    ;; +20 (4B): mov r2, 3          (delay slot: r2 = 3)
    (arc-asm 'mov-ri '(2 3))
    ;; +24 (8B): mov r4, LIMM       (r4 = #x00002000)
    (arc-asm 'mov-rl '(4 nil) :limm #x00002000)
    ;; +32 (4B): st r3, [r4, 0]     (mem[0x2000] = 165)
    (arc-asm 'st-rri-2 '(3 4 0))
    ;; +36 (2B): brk_s              (halt after store)
    (arc-asm 'brk_s- nil)
    ;; +38 (2B): nop_s              (align triple to +40)
    (arc-asm 'nop_s- nil)
    ;; +40 (4B): mpy r3, r0, r2     (r3 = 55 * 3 = 165 = #xA5)
    (arc-asm 'mpy-rrr '(3 0 2))
    ;; +44 (2B): j_s [blink]        (return to +24)
    (arc-asm 'j_s-k-3 '(31)))
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (23)) *prog*))

(defvar *cpu* (make-arc))
(declaim (type arc *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (arc-emit16 (+ +org+ (* 2 i)) (aref *prog* i)))
    (setf (arc-pc cpu) +org+
          (arc-exc cpu) +exc-none+
          (arc-status cpu) 0
          (arc-lp-end cpu) 0)
    (let ((n (arc-run cpu 200)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (arc-exc cpu))
      (host-newline))
    (host-write-string "r0=") (host-write-hex (aref (arc-gpr cpu) 0) 8)
    (host-write-string " r3=") (host-write-hex (aref (arc-gpr cpu) 3) 8)
    (host-write-string " mem=") (host-write-hex (with-isa (arc32) (mem 32 #x2000)) 8)
    (host-newline)))

#-ctil (main)
