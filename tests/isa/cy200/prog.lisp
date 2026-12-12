;;;; prog.lisp - assembled CDC Cyber 200 / Model 205 scalar + vector program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy200)

(defconstant +org-bits+ (* #x1000 8))

(defparameter *prog*
  (coerce
   (cy200-assemble
    '((ent 1 4)                         ; R1 = length 4
      (ent 2 0)                         ; R2 = bit base of A = 0x2000 * 8 = 0x10000
      (enthi 2 #x0001)
      (enthi 2 #x0000)
      (ent 3 0)                         ; R3 = bit base of B = 0x2100 * 8 = 0x10800
      (enthi 3 #x0001)
      (enthi 3 #x0800)
      (ent 4 0)                         ; R4 = bit base of C = 0x2200 * 8 = 0x11000
      (enthi 4 #x0001)
      (enthi 4 #x1000)
      (ent 5 0)                         ; R5 = bit base of Z = 0x2300 * 8 = 0x11800
      (enthi 5 #x0001)
      (enthi 5 #x1800)
      (mkdesc 1 2 10)                   ; R10 = desc(4, A)
      (mkdesc 1 3 11)                   ; R11 = desc(4, B)
      (mkdesc 1 4 12)                   ; R12 = desc(4, C)
      (mkdesc 1 5 13)                   ; R13 = desc(4, Z)
      ;; Compare A > B -> control vector Z (g = 4<<5 = 0x80)
      (vcmp #x80 0 10 0 11 0 13)
      ;; Masked VADD: C[i] = A[i] + B[i] where Z[i] == 1 (g = 2)
      (vadd 2 0 10 0 11 13 12)
      ;; Unmasked VSUM of C -> R20
      (vsum 0 0 12 0 0 0 20)
      ;; Scalar check loop: add 1..5 = 15 to R21
      (ent 6 5)
      (ent 21 0)
      loop-s
      (add64 21 6 21)
      (addi 6 -1)
      (bne 6 loop-s)
      (add64 20 21 22)                  ; R22 = vsum(C) + 15
      (halt))
    +org-bits+)
   'vector))

(declaim (type (simple-array (unsigned-byte 32) (30)) *prog*))

(defvar *cpu* (make-cy200))
(declaim (type cy200 *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (with-isa (cy200)
        (set-mem 32 (+ #x1000 (* 4 i)) (aref *prog* i))))
    ;; A = [10, 50, 20, 80], B = [30, 10, 40, 20], C init = [1, 1, 1, 1]
    ;; Z = (A > B) = [0, 1, 0, 1] -> C becomes [1, 60, 1, 100], vsum(C) = 162, +15 = 177!
    (cy200-write-64 cpu (* #x2000 8) 10)
    (cy200-write-64 cpu (+ (* #x2000 8) 64) 50)
    (cy200-write-64 cpu (+ (* #x2000 8) 128) 20)
    (cy200-write-64 cpu (+ (* #x2000 8) 192) 80)
    (cy200-write-64 cpu (* #x2100 8) 30)
    (cy200-write-64 cpu (+ (* #x2100 8) 64) 10)
    (cy200-write-64 cpu (+ (* #x2100 8) 128) 40)
    (cy200-write-64 cpu (+ (* #x2100 8) 192) 20)
    (dotimes (i 4)
      (cy200-write-64 cpu (+ (* #x2200 8) (* i 64)) 1))
    (cy200-reset cpu +org-bits+ 1)
    (let ((n (cy200-run cpu 0 1000)))
      (host-write-string "ran ") (host-write-dec n)
      (host-write-string " exc ") (host-write-dec (cy200-exc cpu))
      (host-newline))
    (host-write-string "r20=") (host-write-dec (aref (cy200-r cpu) 20))
    (host-write-string " r21=") (host-write-dec (aref (cy200-r cpu) 21))
    (host-write-string " r22=") (host-write-dec (aref (cy200-r cpu) 22))
    (host-newline)))

#-ctil (main)
