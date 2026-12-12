;;;; fpu.lisp - MicroBlaze single-precision IEEE 754 FPU instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MBREF] chapter 5 (FPU): 14 single-precision IEEE 754 instructions
;;;; (round-to-nearest-even, FSR flags IO/DZ/OF/UF). Non-commutative ops
;;;; (frsub, fdiv, fcmp.*) place rB on the left and rA on the right.

(in-package :isa.microblaze)

;;; ---- Arithmetic -----------------------------------------------------------

(defmb fadd (:asm "fadd" rd ra rb) (:doc "FP Add Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (mb-fp-accrue cpu (fflags fadd :f32 0 a b))
    (set-reg gpr rd (fadd :f32 0 a b))))

(defmb frsub (:asm "frsub" rd ra rb) (:doc "FP Reverse Subtract Single (rB - rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (mb-fp-accrue cpu (fflags fsub :f32 0 b a))
    (set-reg gpr rd (fsub :f32 0 b a))))

(defmb fmul (:asm "fmul" rd ra rb) (:doc "FP Multiply Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (mb-fp-accrue cpu (fflags fmul :f32 0 a b))
    (set-reg gpr rd (fmul :f32 0 a b))))

(defmb fdiv (:asm "fdiv" rd ra rb) (:doc "FP Divide Single (rB / rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (mb-fp-accrue cpu (fflags fdiv :f32 0 b a))
    (set-reg gpr rd (fdiv :f32 0 b a))))

;;; ---- Comparisons (rB <op> rA -> 1 or 0 in rD) -----------------------------

(defmb fcmp-un (:asm "fcmp.un" rd ra rb) (:doc "FP Compare Unordered")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (or (fsnan-p :f32 a) (fsnan-p :f32 b)) (mb-fp-accrue cpu 1))
    (set-reg gpr rd (funord :f32 b a))))

(defmb fcmp-lt (:asm "fcmp.lt" rd ra rb) (:doc "FP Compare Less Than (rB < rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :lt b a) 0) (mb-fp-accrue cpu 1))
    (set-reg gpr rd (core:flt :f32 b a))))

(defmb fcmp-eq (:asm "fcmp.eq" rd ra rb) (:doc "FP Compare Equal (rB == rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (or (fsnan-p :f32 a) (fsnan-p :f32 b)) (mb-fp-accrue cpu 1))
    (set-reg gpr rd (feq :f32 b a))))

(defmb fcmp-le (:asm "fcmp.le" rd ra rb) (:doc "FP Compare Less Than or Equal (rB <= rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :le b a) 0) (mb-fp-accrue cpu 1))
    (set-reg gpr rd (fle :f32 b a))))

(defmb fcmp-gt (:asm "fcmp.gt" rd ra rb) (:doc "FP Compare Greater Than (rB > rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :lt a b) 0) (mb-fp-accrue cpu 1))
    (set-reg gpr rd (core:flt :f32 a b))))

(defmb fcmp-ne (:asm "fcmp.ne" rd ra rb) (:doc "FP Compare Not Equal (rB != rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (or (fsnan-p :f32 a) (fsnan-p :f32 b)) (mb-fp-accrue cpu 1))
    (set-reg gpr rd (logxor 1 (feq :f32 b a)))))

(defmb fcmp-ge (:asm "fcmp.ge" rd ra rb) (:doc "FP Compare Greater Than or Equal (rB >= rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :le a b) 0) (mb-fp-accrue cpu 1))
    (set-reg gpr rd (fle :f32 a b))))

;;; ---- Conversions and Square Root ------------------------------------------

(defmb flt (:asm "flt" rd ra) (:doc "Convert Signed Int32 to Single")
  (let ((v (sext 32 (reg gpr ra))))
    (mb-fp-accrue cpu (fflags int-to-f :f32 0 v))
    (set-reg gpr rd (int-to-f :f32 0 v))))

(defmb fint (:asm "fint" rd ra) (:doc "Convert Single to Signed Int32")
  (let ((a (reg gpr ra)))
    (if (fnan-p :f32 a)
        (progn (mb-fp-accrue cpu 1)
               (set-reg gpr rd #x80000000))
        (progn (mb-fp-accrue cpu (fflags fcvt-to-int :f32 0 a -2147483648 2147483647))
               (set-reg gpr rd (wrap 32 (fcvt-to-int :f32 0 a -2147483648 2147483647)))))))

(defmb fsqrt (:asm "fsqrt" rd ra) (:doc "FP Square Root Single")
  (let ((a (reg gpr ra)))
    (mb-fp-accrue cpu (fflags fsqrt :f32 0 a))
    (set-reg gpr rd (fsqrt :f32 0 a))))
