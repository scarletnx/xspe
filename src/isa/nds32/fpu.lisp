;;;; fpu.lisp - NDS32 single- and double-precision IEEE 754 FPU semantics (81 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [GDB-NDS32] nds32-cop0.c gives the operations, [GCC-NDS32] the fused
;;;; multiply-adds, [LINUX-NDS32] asm/bitfield.h FPCSR. A result that raises an
;;;; exception whose trap is enabled is not written: (raise :float).

(in-package :isa.nds32)

;;; ---- FPU loads and stores -------------------------------------------------

(defnds flsi (:doc "FP Load Single Immediate")
  (nds-fs-write cpu fst (nds-r32 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 12 i12s2) 2))))))

(defnds flsi.bi (:doc "FP Load Single Immediate Post-Increment")
  (let ((a (reg gpr ra)))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 12 i12s2) 2))))
    (nds-fs-write cpu fst (nds-r32 cpu a))))

(defnds fssi (:doc "FP Store Single Immediate")
  (nds-w32 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 12 i12s2) 2))) (nds-fs-read cpu fst)))

(defnds fssi.bi (:doc "FP Store Single Immediate Post-Increment")
  (let ((a (reg gpr ra)))
    (nds-w32 cpu a (nds-fs-read cpu fst))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 12 i12s2) 2))))))

(defnds fldi (:doc "FP Load Double Immediate")
  (nds-fd-write cpu fdt (nds-r64 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 12 i12s2) 2))))))

(defnds fldi.bi (:doc "FP Load Double Immediate Post-Increment")
  (let ((a (reg gpr ra)))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 12 i12s2) 2))))
    (nds-fd-write cpu fdt (nds-r64 cpu a))))

(defnds fsdi (:doc "FP Store Double Immediate")
  (nds-w64 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 12 i12s2) 2))) (nds-fd-read cpu fdt)))

(defnds fsdi.bi (:doc "FP Store Double Immediate Post-Increment")
  (let ((a (reg gpr ra)))
    (nds-w64 cpu a (nds-fd-read cpu fdt))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 12 i12s2) 2))))))

(defnds fls (:doc "FP Load Single Indexed")
  (nds-fs-write cpu fst (nds-r32 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))

(defnds fls.bi (:doc "FP Load Single Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (nds-fs-write cpu fst (nds-r32 cpu a))))

(defnds fss (:doc "FP Store Single Indexed")
  (nds-w32 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))) (nds-fs-read cpu fst)))

(defnds fss.bi (:doc "FP Store Single Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (nds-w32 cpu a (nds-fs-read cpu fst))
    (set-reg gpr ra (wrap 32 (+ a off)))))

(defnds fld (:doc "FP Load Double Indexed")
  (nds-fd-write cpu fdt (nds-r64 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))

(defnds fld.bi (:doc "FP Load Double Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (nds-fd-write cpu fdt (nds-r64 cpu a))))

(defnds fsd (:doc "FP Store Double Indexed")
  (nds-w64 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))) (nds-fd-read cpu fdt)))

(defnds fsd.bi (:doc "FP Store Double Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (nds-w64 cpu a (nds-fd-read cpu fdt))
    (set-reg gpr ra (wrap 32 (+ a off)))))

;;; ---- Single-precision arithmetic, FMA, sign, move & compare ---------------

(defnds fadds (:doc "FP Add Single")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (nds-accrue-fflags cpu (fflags fadd :f32 rm a b))
        (raise :float)
        (nds-fs-out cpu fst (fadd :f32 rm a b)))))

(defnds fsubs (:doc "FP Subtract Single")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (nds-accrue-fflags cpu (fflags fsub :f32 rm a b))
        (raise :float)
        (nds-fs-out cpu fst (fsub :f32 rm a b)))))

(defnds fmuls (:doc "FP Multiply Single")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (nds-accrue-fflags cpu (fflags fmul :f32 rm a b))
        (raise :float)
        (nds-fs-out cpu fst (fmul :f32 rm a b)))))

(defnds fdivs (:doc "FP Divide Single")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (nds-accrue-fflags cpu (fflags fdiv :f32 rm a b))
        (raise :float)
        (nds-fs-out cpu fst (fdiv :f32 rm a b)))))

(defnds fmadds (:doc "FP Multiply-Add Single (fst = fst + fsa * fsb)")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)) (c (nds-fs-in cpu fst)))
    (if (nds-accrue-fflags cpu (fflags ffma :f32 rm a b c))
        (raise :float)
        (nds-fs-out cpu fst (ffma :f32 rm a b c)))))

(defnds fmsubs (:doc "FP Multiply-Subtract Single (fst = fst - fsa * fsb)")
  (let ((rm (nds-fp-rm cpu)) (a (fneg :f32 (nds-fs-in cpu fsa))) (b (nds-fs-in cpu fsb)) (c (nds-fs-in cpu fst)))
    (if (nds-accrue-fflags cpu (fflags ffma :f32 rm a b c))
        (raise :float)
        (nds-fs-out cpu fst (ffma :f32 rm a b c)))))

(defnds fnmadds (:doc "FP Negated Multiply-Add Single (fst = -(fst + fsa * fsb))")
  (let ((rm (nds-fp-rm cpu)) (a (fneg :f32 (nds-fs-in cpu fsa))) (b (nds-fs-in cpu fsb)) (c (fneg :f32 (nds-fs-in cpu fst))))
    (if (nds-accrue-fflags cpu (fflags ffma :f32 rm a b c))
        (raise :float)
        (nds-fs-out cpu fst (ffma :f32 rm a b c)))))

(defnds fnmsubs (:doc "FP Negated Multiply-Subtract Single (fst = fsa * fsb - fst)")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)) (c (fneg :f32 (nds-fs-in cpu fst))))
    (if (nds-accrue-fflags cpu (fflags ffma :f32 rm a b c))
        (raise :float)
        (nds-fs-out cpu fst (ffma :f32 rm a b c)))))

(defnds fcpyss (:doc "FP Copy Sign Single")
  (nds-fs-write cpu fst (fcopysign :f32 (nds-fs-read cpu fsa) (nds-fs-read cpu fsb))))

(defnds fcpynss (:doc "FP Copy Negated Sign Single")
  (nds-fs-write cpu fst (fcopysign :f32 (nds-fs-read cpu fsa) (fneg :f32 (nds-fs-read cpu fsb)))))

(defnds fcmovns (:doc "FP Conditional Move Single if fsb != 0")
  (when (/= (nds-fs-read cpu fsb) 0) (nds-fs-write cpu fst (nds-fs-read cpu fsa))))

(defnds fcmovzs (:doc "FP Conditional Move Single if fsb == 0")
  (when (= (nds-fs-read cpu fsb) 0) (nds-fs-write cpu fst (nds-fs-read cpu fsa))))

(defnds fsqrts (:doc "FP Square Root Single")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags fsqrt :f32 rm a))
        (raise :float)
        (nds-fs-out cpu fst (fsqrt :f32 rm a)))))

(defnds fabss (:doc "FP Absolute Value Single")
  (nds-fs-write cpu fst (fabs :f32 (nds-fs-read cpu fsa))))

(defnds fs2d (:doc "Convert Single to Double")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags fcvt :f64 :f32 rm a))
        (raise :float)
        (nds-fd-out cpu fdt (fcvt :f64 :f32 rm a)))))

(defnds fui2s (:doc "Convert Unsigned 32-bit Int in FPR to Single")
  (let ((rm (nds-fp-rm cpu)) (v (nds-fs-read cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags int-to-f :f32 rm v))
        (raise :float)
        (nds-fs-out cpu fst (int-to-f :f32 rm v)))))

(defnds fsi2s (:doc "Convert Signed 32-bit Int in FPR to Single")
  (let ((rm (nds-fp-rm cpu)) (v (sext 32 (nds-fs-read cpu fsa))))
    (if (nds-accrue-fflags cpu (fflags int-to-f :f32 rm v))
        (raise :float)
        (nds-fs-out cpu fst (int-to-f :f32 rm v)))))

(defnds fs2ui (:doc "Convert Single to Unsigned 32-bit Int")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f32 rm a 0 4294967295))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f32 rm a 0 4294967295))))))

(defnds fs2ui.z (:doc "Convert Single to Unsigned 32-bit Int (RTZ)")
  (let ((a (nds-fs-in cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f32 2 a 0 4294967295))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f32 2 a 0 4294967295))))))

(defnds fs2si (:doc "Convert Single to Signed 32-bit Int")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fs-in cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f32 rm a -2147483648 2147483647))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f32 rm a -2147483648 2147483647))))))

(defnds fs2si.z (:doc "Convert Single to Signed 32-bit Int (RTZ)")
  (let ((a (nds-fs-in cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f32 2 a -2147483648 2147483647))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f32 2 a -2147483648 2147483647))))))

(defnds fcmpeqs (:doc "FP Compare Equal Single")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fsnan-p :f32 a) (fsnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (feq :f32 a b)))))

(defnds fcmpeqs.e (:doc "FP Compare Equal Single (Signaling)")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fnan-p :f32 a) (fnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (feq :f32 a b)))))

(defnds fcmplts (:doc "FP Compare Less Than Single")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fsnan-p :f32 a) (fsnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (flt :f32 a b)))))

(defnds fcmplts.e (:doc "FP Compare Less Than Single (Signaling)")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fnan-p :f32 a) (fnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (flt :f32 a b)))))

(defnds fcmples (:doc "FP Compare Less or Equal Single")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fsnan-p :f32 a) (fsnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (fle :f32 a b)))))

(defnds fcmples.e (:doc "FP Compare Less or Equal Single (Signaling)")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fnan-p :f32 a) (fnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (fle :f32 a b)))))

(defnds fcmpuns (:doc "FP Compare Unordered Single")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fsnan-p :f32 a) (fsnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (funord :f32 a b)))))

(defnds fcmpuns.e (:doc "FP Compare Unordered Single (Signaling)")
  (let ((a (nds-fs-in cpu fsa)) (b (nds-fs-in cpu fsb)))
    (if (and (or (fnan-p :f32 a) (fnan-p :f32 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (funord :f32 a b)))))

;;; ---- Double-precision arithmetic, FMA, sign, move & compare ---------------

(defnds faddd (:doc "FP Add Double")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (nds-accrue-fflags cpu (fflags fadd :f64 rm a b))
        (raise :float)
        (nds-fd-out cpu fdt (fadd :f64 rm a b)))))

(defnds fsubd (:doc "FP Subtract Double")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (nds-accrue-fflags cpu (fflags fsub :f64 rm a b))
        (raise :float)
        (nds-fd-out cpu fdt (fsub :f64 rm a b)))))

(defnds fmuld (:doc "FP Multiply Double")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (nds-accrue-fflags cpu (fflags fmul :f64 rm a b))
        (raise :float)
        (nds-fd-out cpu fdt (fmul :f64 rm a b)))))

(defnds fdivd (:doc "FP Divide Double")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (nds-accrue-fflags cpu (fflags fdiv :f64 rm a b))
        (raise :float)
        (nds-fd-out cpu fdt (fdiv :f64 rm a b)))))

(defnds fmaddd (:doc "FP Multiply-Add Double (fdt = fdt + fda * fdb)")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)) (c (nds-fd-in cpu fdt)))
    (if (nds-accrue-fflags cpu (fflags ffma :f64 rm a b c))
        (raise :float)
        (nds-fd-out cpu fdt (ffma :f64 rm a b c)))))

(defnds fmsubd (:doc "FP Multiply-Subtract Double (fdt = fdt - fda * fdb)")
  (let ((rm (nds-fp-rm cpu)) (a (fneg :f64 (nds-fd-in cpu fda))) (b (nds-fd-in cpu fdb)) (c (nds-fd-in cpu fdt)))
    (if (nds-accrue-fflags cpu (fflags ffma :f64 rm a b c))
        (raise :float)
        (nds-fd-out cpu fdt (ffma :f64 rm a b c)))))

(defnds fnmaddd (:doc "FP Negated Multiply-Add Double")
  (let ((rm (nds-fp-rm cpu)) (a (fneg :f64 (nds-fd-in cpu fda))) (b (nds-fd-in cpu fdb)) (c (fneg :f64 (nds-fd-in cpu fdt))))
    (if (nds-accrue-fflags cpu (fflags ffma :f64 rm a b c))
        (raise :float)
        (nds-fd-out cpu fdt (ffma :f64 rm a b c)))))

(defnds fnmsubd (:doc "FP Negated Multiply-Subtract Double")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)) (c (fneg :f64 (nds-fd-in cpu fdt))))
    (if (nds-accrue-fflags cpu (fflags ffma :f64 rm a b c))
        (raise :float)
        (nds-fd-out cpu fdt (ffma :f64 rm a b c)))))

(defnds fcpysd (:doc "FP Copy Sign Double")
  (nds-fd-write cpu fdt (fcopysign :f64 (nds-fd-read cpu fda) (nds-fd-read cpu fdb))))

(defnds fcpynsd (:doc "FP Copy Negated Sign Double")
  (nds-fd-write cpu fdt (fcopysign :f64 (nds-fd-read cpu fda) (fneg :f64 (nds-fd-read cpu fdb)))))

(defnds fcmovnd (:doc "FP Conditional Move Double if fsb != 0")
  (when (/= (nds-fs-read cpu fsb) 0) (nds-fd-write cpu fdt (nds-fd-read cpu fda))))

(defnds fcmovzd (:doc "FP Conditional Move Double if fsb == 0")
  (when (= (nds-fs-read cpu fsb) 0) (nds-fd-write cpu fdt (nds-fd-read cpu fda))))

(defnds fsqrtd (:doc "FP Square Root Double")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)))
    (if (nds-accrue-fflags cpu (fflags fsqrt :f64 rm a))
        (raise :float)
        (nds-fd-out cpu fdt (fsqrt :f64 rm a)))))

(defnds fabsd (:doc "FP Absolute Value Double")
  (nds-fd-write cpu fdt (fabs :f64 (nds-fd-read cpu fda))))

(defnds fd2s (:doc "Convert Double to Single")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)))
    (if (nds-accrue-fflags cpu (fflags fcvt :f32 :f64 rm a))
        (raise :float)
        (nds-fs-out cpu fst (fcvt :f32 :f64 rm a)))))

(defnds fui2d (:doc "Convert Unsigned 32-bit Int in FPR to Double")
  (let ((rm (nds-fp-rm cpu)) (v (nds-fs-read cpu fsa)))
    (if (nds-accrue-fflags cpu (fflags int-to-f :f64 rm v))
        (raise :float)
        (nds-fd-out cpu fdt (int-to-f :f64 rm v)))))

(defnds fsi2d (:doc "Convert Signed 32-bit Int in FPR to Double")
  (let ((rm (nds-fp-rm cpu)) (v (sext 32 (nds-fs-read cpu fsa))))
    (if (nds-accrue-fflags cpu (fflags int-to-f :f64 rm v))
        (raise :float)
        (nds-fd-out cpu fdt (int-to-f :f64 rm v)))))

(defnds fd2ui (:doc "Convert Double to Unsigned 32-bit Int")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f64 rm a 0 4294967295))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f64 rm a 0 4294967295))))))

(defnds fd2ui.z (:doc "Convert Double to Unsigned 32-bit Int (RTZ)")
  (let ((a (nds-fd-in cpu fda)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f64 2 a 0 4294967295))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f64 2 a 0 4294967295))))))

(defnds fd2si (:doc "Convert Double to Signed 32-bit Int")
  (let ((rm (nds-fp-rm cpu)) (a (nds-fd-in cpu fda)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f64 rm a -2147483648 2147483647))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f64 rm a -2147483648 2147483647))))))

(defnds fd2si.z (:doc "Convert Double to Signed 32-bit Int (RTZ)")
  (let ((a (nds-fd-in cpu fda)))
    (if (nds-accrue-fflags cpu (fflags fcvt-to-int :f64 2 a -2147483648 2147483647))
        (raise :float)
        (nds-fs-write cpu fst (wrap 32 (fcvt-to-int :f64 2 a -2147483648 2147483647))))))

(defnds fcmpeqd (:doc "FP Compare Equal Double")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fsnan-p :f64 a) (fsnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (feq :f64 a b)))))

(defnds fcmpeqd.e (:doc "FP Compare Equal Double (Signaling)")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fnan-p :f64 a) (fnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (feq :f64 a b)))))

(defnds fcmpltd (:doc "FP Compare Less Than Double")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fsnan-p :f64 a) (fsnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (flt :f64 a b)))))

(defnds fcmpltd.e (:doc "FP Compare Less Than Double (Signaling)")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fnan-p :f64 a) (fnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (flt :f64 a b)))))

(defnds fcmpled (:doc "FP Compare Less or Equal Double")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fsnan-p :f64 a) (fsnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (fle :f64 a b)))))

(defnds fcmpled.e (:doc "FP Compare Less or Equal Double (Signaling)")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fnan-p :f64 a) (fnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (fle :f64 a b)))))

(defnds fcmpund (:doc "FP Compare Unordered Double")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fsnan-p :f64 a) (fsnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (funord :f64 a b)))))

(defnds fcmpund.e (:doc "FP Compare Unordered Double (Signaling)")
  (let ((a (nds-fd-in cpu fda)) (b (nds-fd-in cpu fdb)))
    (if (and (or (fnan-p :f64 a) (fnan-p :f64 b)) (nds-accrue-fflags cpu 1))
        (raise :float)
        (nds-fs-write cpu fst (funord :f64 a b)))))

;;; ---- GPR <-> FPR / FPCSR / FPCFG transfers --------------------------------

(defnds fmfsr (:doc "Move From Single FPR to GPR")
  (set-reg gpr rt (nds-fs-read cpu fsa)))

(defnds fmtsr (:doc "Move From GPR to Single FPR")
  (nds-fs-write cpu fsa (reg gpr rt)))

(defnds fmfdr (:doc "Move Double FPR to GPR Pair")
  (nds-pair-write cpu rt (nds-fd-read cpu fda)))

(defnds fmtdr (:doc "Move GPR Pair to Double FPR")
  (nds-fd-write cpu fda (nds-pair-read cpu rt)))

(defnds fmfcfg (:doc "Move From FPCFG to GPR")
  (set-reg gpr rt (nds-config-value :fpcfg)))

(defnds fmfcsr (:doc "Move From FPCSR to GPR")
  (set-reg gpr rt (nds32-fpcsr cpu)))

(defnds fmtcsr (:doc "Move From GPR to FPCSR")
  (setf (nds32-fpcsr cpu) (logand (reg gpr rt) #xFFFFF)))
