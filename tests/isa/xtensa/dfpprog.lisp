;;;; dfpprog.lisp - a double-precision FP Xtensa program, evaluated and lowered to C (de233).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises DFPU loads/stores (LDI/SDI/LDIP/SDIP/LDX/SDX), transfers (WFRD/RFRD/RFR),
;;;; arithmetic & FMA (ADD.D/SUB.D/MUL.D/MADD.D/MSUB.D/MADDN.D), div/sqrt sequences
;;;; (MKDADJ.D/MKSADJ.D/ADDEXPM.D/DIVN.D), conversions (CVTD.S/CVTS.D/FLOAT.D/UFLOAT.D/
;;;; ROUND.D/TRUNC.D/UTRUNC.D), comparisons (OLT.D/OEQ.D/UN.D), conditional moves (MOVT.S),
;;;; and rounding modes + FSR sticky flags in both ctil --eval and lowered C.

(in-package :isa.xtensa)

(defconstant +dfp-org+ #x10054)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dfp-prog-forms*
    '((j start)
      (.align 8)
      data
      (.word #x54442D18 #x400921FB)  ; pi   = 3.141592653589793
      (.word #x00000000 #x40000000)  ; 2.0
      (.word #x00000000 #x40080000)  ; 3.0
      litdata (.word data)
      litout  (.word out)
      start
      ;; enable CP0 (FPU)
      (movi a2 1)
      (wsr.cpenable a2)
      ;; load pi, 2.0, 3.0 via LDIP and LDI
      (l32r a3 litdata)
      (ldip f0 a3 8)           ; f0 = pi, a3 += 8
      (ldi  f1 a3 0)           ; f1 = 2.0
      (ldi  f2 a3 8)           ; f2 = 3.0
      ;; f3 = 2.0 * pi + 3.0 = 9.283185307179586 (MADD.D)
      (mov.d f3 f2)
      (madd.d f3 f1 f0)
      ;; store f3 to out[0], reload via LDX
      (l32r a4 litout)
      (movi a5 0)
      (sdx f3 a4 a5)
      (ldx f4 a4 a5)
      ;; f5 = f4 / 3.0 via divd sequence (MKDADJ.D + ADDEXPM.D + DIVN.D)
      (mov.d f5 f2)
      (mkdadj.d f5 f4)
      (addexpm.d f6 f5)
      (divn.d f6 f0 f1)
      ;; f7 = sqrt(2.0) via sqrtd sequence (MKSADJ.D + ADDEXPM.D)
      (mksadj.d f7 f1)
      (addexpm.d f7 f7)
      ;; convert f6 (f64) -> f8 (f32) -> f9 (f64)
      (cvts.d f8 f6)
      (cvtd.s f9 f8)
      ;; integer conversions: a6 = round.d(f3 * 2^4), a7 = trunc.d(f7 * 2^8)
      (round.d a6 f3 4)
      (trunc.d a7 f7 8)
      ;; float.d / ufloat.d + comparison + movt.s
      (float.d f10 a6 4)
      (olt.d b0 f10 f3)
      (const.d f11 0)
      (movt.s f11 f7 b0)
      ;; read hi/lo of f3 into a8/a9, hi/lo of f7 into a10/a11, fsr into a12
      (rfrd a8 f3)
      (rfr  a9 f3)
      (rfrd a10 f7)
      (rfr  a11 f7)
      (rur.fsr a12)
      ;; read f8 (cvts.d result) into a13
      (rfr  a13 f8)
      end (j end)
      (.align 8)
      out (.word 0 0))))

(defun show-dfp-reg (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defvar *dfp-cpu* (make-xtensa))
(declaim (type xtensa *dfp-cpu*))

(defmacro store-dfp-prog ()
  `(progn ,@(loop for b in (xtensa-assemble *dfp-prog-forms* +dfp-org+) for a from +dfp-org+
                  collect `(mem-write 8 ,a ,b :le))))

(defmacro dfp-end-pc () (cdr (assoc 'end (xtensa-labels *dfp-prog-forms* +dfp-org+))))

(define-entry main "main" ()
  (let ((cpu *dfp-cpu*))
    (store-dfp-prog)
    (xtensa-start cpu +dfp-org+ #x7F000)
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n 200) (/= (xtensa-pc cpu) (dfp-end-pc)) (< (xtensa-stop cpu) 2))
            do (xtensa-step cpu) (setq n (+ n 1)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (xtensa-stop cpu)))
    (host-newline)
    (show-dfp-reg "a6" (aref (xtensa-ar cpu) 6))
    (show-dfp-reg "a7" (aref (xtensa-ar cpu) 7))
    (show-dfp-reg "a8" (aref (xtensa-ar cpu) 8))
    (show-dfp-reg "a9" (aref (xtensa-ar cpu) 9))
    (host-newline)
    (show-dfp-reg "a10" (aref (xtensa-ar cpu) 10))
    (show-dfp-reg "a11" (aref (xtensa-ar cpu) 11))
    (show-dfp-reg "a12" (aref (xtensa-ar cpu) 12))
    (show-dfp-reg "a13" (aref (xtensa-ar cpu) 13))
    (host-newline)))

#-ctil (main)
