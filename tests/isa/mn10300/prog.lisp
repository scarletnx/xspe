;;;; prog.lisp - an AM33-2 programme evaluated in ctil and lowered to native C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises:
;;;;   - setlb / lne zero-overhead loop summing 10..1 into d0 (= 55)
;;;;   - call / retf subroutine computing d2 = d0*4 + 1 (= 221)
;;;;   - AM33 MAC computing 7*6 + 3*4 = 54 in r3
;;;;   - AM33 0xF7 parallel add_sub computing r4 = 15, r5 = 7
;;;;   - AM33-2 IEEE 754 FPU computing trunc(55.0f * 1.5f) = 82 in r6
;;;;   - halts via BREAK

(in-package :isa.mn10300)

(defconstant +org+ #x1000)
(defconstant +sp+ #x4000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    '((mov-i8-d 0 0)                     ; d0 = 0
      (mov-i8-d 10 1)                    ; d1 = 10
      (setlb)                            ; hardware loop start
      (add-d-d 1 0)                      ; d0 += d1
      (add-i8-d -1 1)                    ; d1 -= 1
      (lne)                              ; loop while d1 != 0 -> d0 = 55
      (call16 sub #x00 0)                ; d2 = d0*4 + 1 = 221
      ;; AM33 MAC: 7*6 + 3*4 = 54 -> r3
      (am33-mov-i8-r 7 0)
      (am33-mov-i8-r 6 1)
      (am33-mac 0 1)
      (am33-mov-i8-r 3 0)
      (am33-mov-i8-r 4 1)
      (am33-mac 0 1)
      (am33-mov-xr-r 4 3)                ; r3 = mcrl = 54
      ;; AM33 0xF7 parallel add_sub: r4=10+5=15, r5=12-5=7
      (am33-mov-i8-r 5 0)
      (am33-mov-i8-r 10 4)
      (am33-mov-i8-r 12 5)
      (am33-par #x20 0 4 0 5)            ; (r4 += r0) || (r5 -= r0)
      ;; AM33-2 FPU: trunc(float(55) * 1.5f) = 82 -> r6
      (fmov-r-fs 12 0)                   ; fs0 = d0 (55)
      (itof 0 0)                         ; fs0 = 55.0f
      (fmov-i32-fs #x3FC00000 1)         ; fs1 = 1.5f
      (fmul3 0 1 2)                      ; fs2 = 82.5f
      (ftoi 2 2)                         ; fs2 = 82 (nearest-even -> 82)
      (fmov-fs-r 2 6)                    ; r6 = 82
      (break)
      sub
      (mov-d-d 0 2)                      ; d2 = d0
      (asl2 2)                           ; d2 = d0 * 4
      (inc-d 2)                          ; d2 = d0 * 4 + 1
      (retf #x00 0))))

(defvar *cpu* (make-mn10300))
(declaim (type mn10300 *cpu*))

(defmacro store-prog ()
  (let ((arr (mn-assemble *prog-forms* +org+)))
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
    (am33_2-start cpu +org+ +sp+)
    (let ((n (am33_2-run cpu 200)))
      (declare (type u32 n))
      (host-write-string "am33_2:")
      (show-reg "steps" n)
      (show-reg "d0" (aref (mn10300-r cpu) 12))
      (show-reg "d2" (aref (mn10300-r cpu) 14))
      (show-reg "r3" (aref (mn10300-r cpu) 3))
      (show-reg "r4" (aref (mn10300-r cpu) 4))
      (show-reg "r5" (aref (mn10300-r cpu) 5))
      (show-reg "r6" (aref (mn10300-r cpu) 6))
      (show-reg "sp" (mn10300-sp cpu))
      (host-newline)))
  0)

#-ctil (main)
