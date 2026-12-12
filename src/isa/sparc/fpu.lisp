;;;; fpu.lisp - SPARC v7/v8/v9 IEEE 754 FPU (FPop1 & FPop2: single/double arithmetic,
;;;;            conversions, comparisons, FMOVcc, FMOVr).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

;;; ---- FPop1: Sign Manipulation (no exceptions) ------------------------------

(defsparc fmovs (:asm "fmovs" frs2 frd) (:doc "FP Move Single")
  (sparc-fset-s cpu frd (sparc-fget-s cpu frs2)))

(defsparc fmovd (:asm "fmovd" frs2 frd) (:doc "FP Move Double (v9)")
  (sparc-fset-d cpu frd (sparc-fget-d cpu frs2)))

(defsparc fnegs (:asm "fnegs" frs2 frd) (:doc "FP Negate Single")
  (sparc-fset-s cpu frd (fneg :f32 (sparc-fget-s cpu frs2))))

(defsparc fnegd (:asm "fnegd" frs2 frd) (:doc "FP Negate Double (v9)")
  (sparc-fset-d cpu frd (fneg :f64 (sparc-fget-d cpu frs2))))

(defsparc fabss (:asm "fabss" frs2 frd) (:doc "FP Absolute Value Single")
  (sparc-fset-s cpu frd (fabs :f32 (sparc-fget-s cpu frs2))))

(defsparc fabsd (:asm "fabsd" frs2 frd) (:doc "FP Absolute Value Double (v9)")
  (sparc-fset-d cpu frd (fabs :f64 (sparc-fget-d cpu frs2))))

;;; ---- FPop1: Square Root ----------------------------------------------------

(defsparc fsqrts (:asm "fsqrts" frs2 frd) (:doc "FP Square Root Single")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-s cpu frs2)))
    (sparc-fp-accrue cpu (fflags fsqrt :f32 rm a))
    (sparc-fset-s cpu frd (fsqrt :f32 rm a))))

(defsparc fsqrtd (:asm "fsqrtd" frs2 frd) (:doc "FP Square Root Double")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-d cpu frs2)))
    (sparc-fp-accrue cpu (fflags fsqrt :f64 rm a))
    (sparc-fset-d cpu frd (fsqrt :f64 rm a))))

;;; ---- FPop1: Binary Arithmetic (Single, Double, FsMULD) ---------------------

(defsparc fadds (:asm "fadds" frs1 frs2 frd) (:doc "FP Add Single")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-s cpu frs1)) (b (sparc-fget-s cpu frs2)))
    (sparc-fp-accrue cpu (fflags fadd :f32 rm a b))
    (sparc-fset-s cpu frd (fadd :f32 rm a b))))

(defsparc faddd (:asm "faddd" frs1 frs2 frd) (:doc "FP Add Double")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-d cpu frs1)) (b (sparc-fget-d cpu frs2)))
    (sparc-fp-accrue cpu (fflags fadd :f64 rm a b))
    (sparc-fset-d cpu frd (fadd :f64 rm a b))))

(defsparc fsubs (:asm "fsubs" frs1 frs2 frd) (:doc "FP Subtract Single")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-s cpu frs1)) (b (sparc-fget-s cpu frs2)))
    (sparc-fp-accrue cpu (fflags fsub :f32 rm a b))
    (sparc-fset-s cpu frd (fsub :f32 rm a b))))

(defsparc fsubd (:asm "fsubd" frs1 frs2 frd) (:doc "FP Subtract Double")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-d cpu frs1)) (b (sparc-fget-d cpu frs2)))
    (sparc-fp-accrue cpu (fflags fsub :f64 rm a b))
    (sparc-fset-d cpu frd (fsub :f64 rm a b))))

(defsparc fmuls (:asm "fmuls" frs1 frs2 frd) (:doc "FP Multiply Single")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-s cpu frs1)) (b (sparc-fget-s cpu frs2)))
    (sparc-fp-accrue cpu (fflags fmul :f32 rm a b))
    (sparc-fset-s cpu frd (fmul :f32 rm a b))))

(defsparc fmuld (:asm "fmuld" frs1 frs2 frd) (:doc "FP Multiply Double")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-d cpu frs1)) (b (sparc-fget-d cpu frs2)))
    (sparc-fp-accrue cpu (fflags fmul :f64 rm a b))
    (sparc-fset-d cpu frd (fmul :f64 rm a b))))

(defsparc fdivs (:asm "fdivs" frs1 frs2 frd) (:doc "FP Divide Single")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-s cpu frs1)) (b (sparc-fget-s cpu frs2)))
    (sparc-fp-accrue cpu (fflags fdiv :f32 rm a b))
    (sparc-fset-s cpu frd (fdiv :f32 rm a b))))

(defsparc fdivd (:asm "fdivd" frs1 frs2 frd) (:doc "FP Divide Double")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-d cpu frs1)) (b (sparc-fget-d cpu frs2)))
    (sparc-fp-accrue cpu (fflags fdiv :f64 rm a b))
    (sparc-fset-d cpu frd (fdiv :f64 rm a b))))

(defsparc fsmuld (:asm "fsmuld" frs1 frs2 frd) (:doc "FP Multiply Single to Double (exact widening, v8+)")
  (let* ((rm (sparc-fp-rm cpu))
         (a (fcvt :f64 :f32 0 (sparc-fget-s cpu frs1)))
         (b (fcvt :f64 :f32 0 (sparc-fget-s cpu frs2))))
    (sparc-fp-accrue cpu (fflags fmul :f64 rm a b))
    (sparc-fset-d cpu frd (fmul :f64 rm a b))))

;;; ---- FPop1: Integer <-> Float & Format Conversions -------------------------

(defsparc fitos (:asm "fitos" frs2 frd) (:doc "Convert Signed Int32 to Single")
  (let ((rm (sparc-fp-rm cpu)) (v (sext 32 (sparc-fget-s cpu frs2))))
    (sparc-fp-accrue cpu (fflags int-to-f :f32 rm v))
    (sparc-fset-s cpu frd (int-to-f :f32 rm v))))

(defsparc fitod (:asm "fitod" frs2 frd) (:doc "Convert Signed Int32 to Double")
  (let ((rm (sparc-fp-rm cpu)) (v (sext 32 (sparc-fget-s cpu frs2))))
    (sparc-fp-accrue cpu (fflags int-to-f :f64 rm v))
    (sparc-fset-d cpu frd (int-to-f :f64 rm v))))

(defsparc fxtos (:asm "fxtos" frs2 frd) (:doc "Convert Signed Int64 to Single (v9)")
  (let ((rm (sparc-fp-rm cpu)) (v (sext 64 (sparc-fget-d cpu frs2))))
    (sparc-fp-accrue cpu (fflags int-to-f :f32 rm v))
    (sparc-fset-s cpu frd (int-to-f :f32 rm v))))

(defsparc fxtod (:asm "fxtod" frs2 frd) (:doc "Convert Signed Int64 to Double (v9)")
  (let ((rm (sparc-fp-rm cpu)) (v (sext 64 (sparc-fget-d cpu frs2))))
    (sparc-fp-accrue cpu (fflags int-to-f :f64 rm v))
    (sparc-fset-d cpu frd (int-to-f :f64 rm v))))

;; SPARC F{s,d}TO{i,x} always round toward zero (:rtz = 2); NaN saturates to max positive int
(defsparc fstoi (:asm "fstoi" frs2 frd) (:doc "Convert Single to Signed Int32 (RTZ)")
  (let ((a (sparc-fget-s cpu frs2)))
    (if (fnan-p :f32 a)
        (progn (sparc-fp-accrue cpu 1)
               (sparc-fset-s cpu frd #x7FFFFFFF))
        (progn (sparc-fp-accrue cpu (fflags fcvt-to-int :f32 :rtz a -2147483648 2147483647))
               (sparc-fset-s cpu frd (wrap 32 (fcvt-to-int :f32 :rtz a -2147483648 2147483647)))))))

(defsparc fdtoi (:asm "fdtoi" frs2 frd) (:doc "Convert Double to Signed Int32 (RTZ)")
  (let ((a (sparc-fget-d cpu frs2)))
    (if (fnan-p :f64 a)
        (progn (sparc-fp-accrue cpu 1)
               (sparc-fset-s cpu frd #x7FFFFFFF))
        (progn (sparc-fp-accrue cpu (fflags fcvt-to-int :f64 :rtz a -2147483648 2147483647))
               (sparc-fset-s cpu frd (wrap 32 (fcvt-to-int :f64 :rtz a -2147483648 2147483647)))))))

(defsparc fstox (:asm "fstox" frs2 frd) (:doc "Convert Single to Signed Int64 (RTZ, v9)")
  (let ((a (sparc-fget-s cpu frs2)))
    (if (fnan-p :f32 a)
        (progn (sparc-fp-accrue cpu 1)
               (sparc-fset-d cpu frd #x7FFFFFFFFFFFFFFF))
        (progn (sparc-fp-accrue cpu (fflags fcvt-to-int :f32 :rtz a -9223372036854775808 9223372036854775807))
               (sparc-fset-d cpu frd (wrap 64 (fcvt-to-int :f32 :rtz a -9223372036854775808 9223372036854775807)))))))

(defsparc fdtox (:asm "fdtox" frs2 frd) (:doc "Convert Double to Signed Int64 (RTZ, v9)")
  (let ((a (sparc-fget-d cpu frs2)))
    (if (fnan-p :f64 a)
        (progn (sparc-fp-accrue cpu 1)
               (sparc-fset-d cpu frd #x7FFFFFFFFFFFFFFF))
        (progn (sparc-fp-accrue cpu (fflags fcvt-to-int :f64 :rtz a -9223372036854775808 9223372036854775807))
               (sparc-fset-d cpu frd (wrap 64 (fcvt-to-int :f64 :rtz a -9223372036854775808 9223372036854775807)))))))

(defsparc fstod (:asm "fstod" frs2 frd) (:doc "Convert Single to Double")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-s cpu frs2)))
    (sparc-fp-accrue cpu (fflags fcvt :f64 :f32 rm a))
    (sparc-fset-d cpu frd (fcvt :f64 :f32 rm a))))

(defsparc fdtos (:asm "fdtos" frs2 frd) (:doc "Convert Double to Single")
  (let ((rm (sparc-fp-rm cpu)) (a (sparc-fget-d cpu frs2)))
    (sparc-fp-accrue cpu (fflags fcvt :f32 :f64 rm a))
    (sparc-fset-s cpu frd (fcvt :f32 :f64 rm a))))

;;; ---- FPop2: Comparisons (FCMP{s,d} & FCMPE{s,d}) ---------------------------

(defsparc fcmps (:asm "fcmps" cc frs1 frs2) (:doc "FP Compare Single")
  (let* ((a (sparc-fget-s cpu frs1)) (b (sparc-fget-s cpu frs2))
         (fccn (if (model-has :v9) cc 0))
         (res (cond ((/= (funord :f32 a b) 0) 3)
                    ((/= (feq :f32 a b) 0) 0)
                    ((/= (flt :f32 a b) 0) 1)
                    (t 2))))
    (sparc-fp-accrue cpu (fflags feq :f32 a b))
    (sparc-set-fcc cpu fccn res)))

(defsparc fcmpd (:asm "fcmpd" cc frs1 frs2) (:doc "FP Compare Double")
  (let* ((a (sparc-fget-d cpu frs1)) (b (sparc-fget-d cpu frs2))
         (fccn (if (model-has :v9) cc 0))
         (res (cond ((/= (funord :f64 a b) 0) 3)
                    ((/= (feq :f64 a b) 0) 0)
                    ((/= (flt :f64 a b) 0) 1)
                    (t 2))))
    (sparc-fp-accrue cpu (fflags feq :f64 a b))
    (sparc-set-fcc cpu fccn res)))

(defsparc fcmpes (:asm "fcmpes" cc frs1 frs2) (:doc "FP Compare Single with Exception if Unordered")
  (let* ((a (sparc-fget-s cpu frs1)) (b (sparc-fget-s cpu frs2))
         (fccn (if (model-has :v9) cc 0))
         (unord (/= (funord :f32 a b) 0))
         (res (cond (unord 3)
                    ((/= (feq :f32 a b) 0) 0)
                    ((/= (flt :f32 a b) 0) 1)
                    (t 2))))
    (sparc-fp-accrue cpu (if unord 1 0))
    (sparc-set-fcc cpu fccn res)))

(defsparc fcmped (:asm "fcmped" cc frs1 frs2) (:doc "FP Compare Double with Exception if Unordered")
  (let* ((a (sparc-fget-d cpu frs1)) (b (sparc-fget-d cpu frs2))
         (fccn (if (model-has :v9) cc 0))
         (unord (/= (funord :f64 a b) 0))
         (res (cond (unord 3)
                    ((/= (feq :f64 a b) 0) 0)
                    ((/= (flt :f64 a b) 0) 1)
                    (t 2))))
    (sparc-fp-accrue cpu (if unord 1 0))
    (sparc-set-fcc cpu fccn res)))

;;; ---- FPop2: Conditional FP Moves (FMOVcc & FMOVr, v9) ----------------------

(defsparc fmovscc (:asm "fmovscc" cc cond frs2 frd) (:doc "Move FP Single on Condition Code (v9)")
  (when (/= (sparc-eval-movcc cpu cc cond) 0)
    (sparc-fset-s cpu frd (sparc-fget-s cpu frs2))))

(defsparc fmovdcc (:asm "fmovdcc" cc cond frs2 frd) (:doc "Move FP Double on Condition Code (v9)")
  (when (/= (sparc-eval-movcc cpu cc cond) 0)
    (sparc-fset-d cpu frd (sparc-fget-d cpu frs2))))

(defsparc fmovsr (:asm "fmovsr" rcond rs1 frs2 frd) (:doc "Move FP Single on Integer Register Condition (v9)")
  (if (or (= rcond 0) (= rcond 4))
      (raise :illegal)
      (when (/= (sparc-eval-rcond rcond (rget rs1)) 0)
        (sparc-fset-s cpu frd (sparc-fget-s cpu frs2)))))

(defsparc fmovdr (:asm "fmovdr" rcond rs1 frs2 frd) (:doc "Move FP Double on Integer Register Condition (v9)")
  (if (or (= rcond 0) (= rcond 4))
      (raise :illegal)
      (when (/= (sparc-eval-rcond rcond (rget rs1)) 0)
        (sparc-fset-d cpu frd (sparc-fget-d cpu frs2)))))
