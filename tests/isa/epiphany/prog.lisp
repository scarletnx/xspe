;;;; prog.lisp - an Adapteva Epiphany programme evaluated in ctil and lowered to native C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises:
;;;;   - 16-bit loop summing 10..1 into r0 (= 55)
;;;;   - bl / jr lr subroutine computing r2 = r0*4 + 1 (= 221)
;;;;   - bitfield & bit-reversal (bitr, fext, lfsr) into r3
;;;;   - IEEE 754 FPU computing fix(float(55) * 1.5f) = 82 into r4
;;;;   - IALU2 signed int32 mode computing 7*6 + 12 = 54 into r5
;;;;   - halts via IDLE

(in-package :isa.epiphany)

(defconstant +org+ #x1000)
(defconstant +sp+ #x4000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    '((mov8 0 0)
      (mov8 1 10)
      top
      (add16 0 0 1)
      (subi16 1 1 1)
      (bcc16 ne top)
      (bcc bl sub)
      ;; bitr(0x0000000F) = 0xF0000000 -> lsri 24 = 0xF0 -> r3
      (mov8 6 #x0F)
      (bitr 3 6)
      (lsri 3 3 24)
      ;; FPU: float(55) * 1.5f = 82.5f -> fix (RN) = 82 -> r4
      (float 20 0)
      (mov16 21 #x0000)
      (movt 21 #x3FC0)                  ; 1.5f
      (fmul 22 20 21)
      (fix 4 22)
      ;; IALU2 mode (config = 0x00080000): r5 = 12 + 7*6 = 54
      (mov16 25 0)
      (movt 25 #x0008)
      (movts 0 25)
      (mov8 5 12)
      (mov16 26 7)
      (mov16 27 6)
      (fmadd 5 26 27)
      (idle)
      sub
      (lsli 2 0 2)
      (addi 2 2 1)
      (jr 14))))

(defvar *cpu* (make-epiphany))
(declaim (type epiphany *cpu*))

(defmacro store-prog ()
  (let ((arr (ep-assemble *prog-forms* +org+)))
    `(progn ,@(loop for i below (length arr)
                    collect `(mem-write 8 ,(+ +org+ i) ,(aref arr i) :le)))))

(defun show-reg (name v)
  (declare (type u32 v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (epiphany32-start cpu +org+ +sp+)
    (let ((n (epiphany32-run cpu 200)))
      (declare (type u32 n))
      (host-write-string "epiphany32:")
      (show-reg "steps" n)
      (show-reg "r0" (aref (ep-r cpu) 0))
      (show-reg "r2" (aref (ep-r cpu) 2))
      (show-reg "r3" (aref (ep-r cpu) 3))
      (show-reg "r4" (aref (ep-r cpu) 4))
      (show-reg "r5" (aref (ep-r cpu) 5))
      (show-reg "sp" (aref (ep-r cpu) 13))
      (host-newline)))
  0)

#-ctil (main)
