;;;; fpu.lisp - LoongArch single- and double-precision floating-point semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10 chapter 3 (Floating-Point Instructions):
;;;; arithmetic, FMA, min/max/mina/maxa, abs/neg/sqrt/recip/rsqrt/frecipe/frsqrte,
;;;; fscaleb/flogb, fcopysign, fclass, fcmp.cond, conversions (fcvt, ftint*,
;;;; ffint*, frint), fmov/fsel, GPR/FPR/FCSR/FCC transfers, and FP loads/stores.
;;;; The results and flags of the arithmetic are fpval.lisp's.

(in-package :isa.loongarch)

;; A 32-bit result leaves bits 63:32 of the FPR architecturally undefined ([LAREF] 3.1.1.1); [QEMU]
;; sets them to ones after most instructions (nanbox_s) and to other values after FRINT.S and FTINT.
(defmacro la-get-f32 (idx) `(wrap 32 (reg fpr ,idx)))
(defmacro la-set-f32 (idx val) `(set-reg fpr ,idx (logior (ash (undefined 32) 32) (wrap 32 ,val))))
(defmacro la-get-f64 (idx) `(reg fpr ,idx))
(defmacro la-set-f64 (idx val) `(set-reg fpr ,idx (wrap 64 ,val)))

(defmacro la-get-f (fmt idx) (if (eq fmt :f32) `(la-get-f32 ,idx) `(la-get-f64 ,idx)))
(defmacro la-set-f (fmt idx val) (if (eq fmt :f32) `(la-set-f32 ,idx ,val) `(la-set-f64 ,idx ,val)))

(defmacro define-la-fp (stem op rm sources doc)
  "STEM.S and STEM.D: OP of fpval.lisp on the registers SOURCES (fields), rounded in FCSR0.RM with RM;
   its flags go to FCSR0"
  `(progn
     ,@(loop for (suffix fmt long) in '((".S" :f32 "Single") (".D" :f64 "Double"))
             for vars = (subseq '(a b c) 0 (length sources))
             for args = (if rm (cons 'rm vars) vars)
             collect
             `(defla ,(intern (format nil "~A~A" stem suffix)) (:doc ,(format nil "~A ~A" doc long))
                (let (,@(when rm '((rm (la-rm-code cpu))))
                      ,@(loop for v in vars for s in sources collect `(,v (la-get-f ,fmt ,s))))
                  (la-fp-commit (la-fpf ,op ,fmt ,@args)
                    (la-set-f ,fmt fd (la-fp ,op ,fmt ,@args))))))))

;;; ---- Arithmetic ([LAREF] 3.2.1.1-4) ---------------------------------------

(define-la-fp fadd add t (fj fk) "FP Add")
(define-la-fp fsub sub t (fj fk) "FP Subtract")
(define-la-fp fmul mul t (fj fk) "FP Multiply")
(define-la-fp fdiv div t (fj fk) "FP Divide")
(define-la-fp fmadd madd t (fj fk fa) "FP Fused Multiply-Add")
(define-la-fp fmsub msub t (fj fk fa) "FP Fused Multiply-Subtract")
(define-la-fp fnmadd nmadd t (fj fk fa) "FP Fused Negated Multiply-Add")
(define-la-fp fnmsub nmsub t (fj fk fa) "FP Fused Negated Multiply-Subtract")
(define-la-fp fmax max nil (fj fk) "FP Maximum")
(define-la-fp fmin min nil (fj fk) "FP Minimum")
(define-la-fp fmaxa maxa nil (fj fk) "FP Maximum Magnitude")
(define-la-fp fmina mina nil (fj fk) "FP Minimum Magnitude")
(define-la-fp fsqrt sqrt t (fj) "FP Square Root")
(define-la-fp frecip recip t (fj) "FP Reciprocal")
(define-la-fp frsqrt rsqrt t (fj) "FP Reciprocal Square Root")
(define-la-fp flogb logb nil (fj) "FP Extract Unbiased Exponent")
(define-la-fp frint rint t (fj) "FP Round to Integral")

;; The estimates have a relative error under 2^-14 *(unverified)*; [QEMU]
;; gives the rounded quotient, and so does this model.
(define-la-fp frecipe recip t (fj) "FP Reciprocal Estimate")
(define-la-fp frsqrte rsqrt t (fj) "FP Reciprocal Square Root Estimate")

(defla fabs.s (:doc "FP Absolute Value Single")
  (la-set-f32 fd (fabs :f32 (la-get-f32 fj))))

(defla fabs.d (:doc "FP Absolute Value Double")
  (la-set-f64 fd (fabs :f64 (la-get-f64 fj))))

(defla fneg.s (:doc "FP Negate Single")
  (la-set-f32 fd (fneg :f32 (la-get-f32 fj))))

(defla fneg.d (:doc "FP Negate Double")
  (la-set-f64 fd (fneg :f64 (la-get-f64 fj))))

;;; ---- ScaleB, CopySign, Class ([LAREF] 3.2.1.5-6) --------------------------

(defla fscaleb.s (:doc "FP Scale Binary Exponent Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj))
        (n (sext 32 (la-get-f32 fk))))
    (la-fp-commit (la-fpf scaleb :f32 rm a n)
      (la-set-f32 fd (la-fp scaleb :f32 rm a n)))))

(defla fscaleb.d (:doc "FP Scale Binary Exponent Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj))
        (n (sext 64 (la-get-f64 fk))))
    (la-fp-commit (la-fpf scaleb :f64 rm a n)
      (la-set-f64 fd (la-fp scaleb :f64 rm a n)))))

(defla fcopysign.s (:doc "FP Copy Sign Single")
  (la-set-f32 fd (fcopysign :f32 (la-get-f32 fj) (la-get-f32 fk))))

(defla fcopysign.d (:doc "FP Copy Sign Double")
  (la-set-f64 fd (fcopysign :f64 (la-get-f64 fj) (la-get-f64 fk))))

(defla fclass.s (:doc "FP Classify Single ([LAREF] 3.2.1.6)")
  (la-set-f32 fd (la-fp class :f32 (la-get-f32 fj))))

(defla fclass.d (:doc "FP Classify Double ([LAREF] 3.2.1.6)")
  (la-set-f64 fd (la-fp class :f64 (la-get-f64 fj))))

;;; ---- Comparisons ([LAREF] 3.2.1.7) ----------------------------------------

(defmacro define-la-fcmp (name fmt doc)
  `(defla ,name (:doc ,doc)
     (if (la-fcond-p fcond)
         (let ((a (la-get-f ,fmt fj))
               (b (la-get-f ,fmt fk)))
           (la-fp-commit (la-fpf cmp ,fmt fcond a b)
             (setf (aref (loongarch-fcc cpu) cd) (la-fp cmp ,fmt fcond a b))))
         (raise :illegal))))

(define-la-fcmp fcmp.cond.s :f32 "FP Compare Single")
(define-la-fcmp fcmp.cond.d :f64 "FP Compare Double")

;;; ---- Conversions ([LAREF] 3.2.2) ------------------------------------------

(defla fcvt.s.d (:doc "Convert Double to Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj)))
    (la-fp-commit (la-fcvt-flags :f32 :f64 rm a)
      (la-set-f32 fd (la-fcvt :f32 :f64 rm a)))))

(defla fcvt.d.s (:doc "Convert Single to Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj)))
    (la-fp-commit (la-fcvt-flags :f64 :f32 rm a)
      (la-set-f64 fd (la-fcvt :f64 :f32 rm a)))))

(defmacro define-la-ftint (name dst-bits fmt rm-expr doc)
  `(defla ,name (:doc ,doc)
     (let ((rm ,rm-expr)
           (a (la-get-f ,fmt fj)))
       (la-fp-commit (la-ftint-flags ,dst-bits t ,fmt rm a)
         (,(if (= dst-bits 32) 'la-set-f32 'la-set-f64) fd (la-ftint ,dst-bits t ,fmt rm a))))))

;; RM codes in core: 0=:rne 2=:rtz 3=:rup 4=:rdn
(define-la-ftint ftintrm.w.s  32 :f32 4                 "Convert Single to Signed Word (Round -Inf)")
(define-la-ftint ftintrm.w.d  32 :f64 4                 "Convert Double to Signed Word (Round -Inf)")
(define-la-ftint ftintrm.l.s  64 :f32 4                 "Convert Single to Signed Long (Round -Inf)")
(define-la-ftint ftintrm.l.d  64 :f64 4                 "Convert Double to Signed Long (Round -Inf)")
(define-la-ftint ftintrp.w.s  32 :f32 3                 "Convert Single to Signed Word (Round +Inf)")
(define-la-ftint ftintrp.w.d  32 :f64 3                 "Convert Double to Signed Word (Round +Inf)")
(define-la-ftint ftintrp.l.s  64 :f32 3                 "Convert Single to Signed Long (Round +Inf)")
(define-la-ftint ftintrp.l.d  64 :f64 3                 "Convert Double to Signed Long (Round +Inf)")
(define-la-ftint ftintrz.w.s  32 :f32 2                 "Convert Single to Signed Word (Round Toward Zero)")
(define-la-ftint ftintrz.w.d  32 :f64 2                 "Convert Double to Signed Word (Round Toward Zero)")
(define-la-ftint ftintrz.l.s  64 :f32 2                 "Convert Single to Signed Long (Round Toward Zero)")
(define-la-ftint ftintrz.l.d  64 :f64 2                 "Convert Double to Signed Long (Round Toward Zero)")
(define-la-ftint ftintrne.w.s 32 :f32 0                 "Convert Single to Signed Word (Round Nearest Even)")
(define-la-ftint ftintrne.w.d 32 :f64 0                 "Convert Double to Signed Word (Round Nearest Even)")
(define-la-ftint ftintrne.l.s 64 :f32 0                 "Convert Single to Signed Long (Round Nearest Even)")
(define-la-ftint ftintrne.l.d 64 :f64 0                 "Convert Double to Signed Long (Round Nearest Even)")
(define-la-ftint ftint.w.s    32 :f32 (la-rm-code cpu)  "Convert Single to Signed Word (FCSR RM)")
(define-la-ftint ftint.w.d    32 :f64 (la-rm-code cpu)  "Convert Double to Signed Word (FCSR RM)")
(define-la-ftint ftint.l.s    64 :f32 (la-rm-code cpu)  "Convert Single to Signed Long (FCSR RM)")
(define-la-ftint ftint.l.d    64 :f64 (la-rm-code cpu)  "Convert Double to Signed Long (FCSR RM)")

(defla ffint.s.w (:doc "Convert Signed Word in FPR to Single")
  (let ((rm (la-rm-code cpu))
        (v (sext 32 (la-get-f32 fj))))
    (la-fp-commit (fflags int-to-f :f32 rm v)
      (la-set-f32 fd (int-to-f :f32 rm v)))))

(defla ffint.s.l (:doc "Convert Signed Long in FPR to Single")
  (let ((rm (la-rm-code cpu))
        (v (sext 64 (la-get-f64 fj))))
    (la-fp-commit (fflags int-to-f :f32 rm v)
      (la-set-f32 fd (int-to-f :f32 rm v)))))

(defla ffint.d.w (:doc "Convert Signed Word in FPR to Double")
  (let ((rm (la-rm-code cpu))
        (v (sext 32 (la-get-f32 fj))))
    (la-fp-commit (fflags int-to-f :f64 rm v)
      (la-set-f64 fd (int-to-f :f64 rm v)))))

(defla ffint.d.l (:doc "Convert Signed Long in FPR to Double")
  (let ((rm (la-rm-code cpu))
        (v (sext 64 (la-get-f64 fj))))
    (la-fp-commit (fflags int-to-f :f64 rm v)
      (la-set-f64 fd (int-to-f :f64 rm v)))))

;;; ---- Moves, select, FCSR and FCC transfers ([LAREF] 3.2.3) ----------------

(defla fmov.s (:doc "FP Move Single")
  (la-set-f32 fd (la-get-f32 fj)))

(defla fmov.d (:doc "FP Move Double")
  (la-set-f64 fd (la-get-f64 fj)))

(defla fsel (:doc "FP Select by Condition Flag")
  (la-set-f64 fd (if (= (aref (loongarch-fcc cpu) ca) 0)
                     (la-get-f64 fj)
                     (la-get-f64 fk))))

(defla movgr2fr.w (:doc "Move GPR Low Word to FPR Low Word")
  (set-reg fpr fd (logior (logand (reg fpr fd) #xFFFFFFFF00000000)
                          (wrap 32 (reg gpr rj)))))

(defla movgr2fr.d (:doc "Move GPR Doubleword to FPR")
  (la-set-f64 fd (reg gpr rj)))

(defla movgr2frh.w (:doc "Move GPR Low Word to FPR High Word")
  (set-reg fpr fd (logior (logand (reg fpr fd) #x00000000FFFFFFFF)
                          (ash (wrap 32 (reg gpr rj)) 32))))

(defla movfr2gr.s (:doc "Move FPR Low Word to GPR (Sign-Extended)")
  (set-reg gpr rd (la-word-res (la-get-f32 fj))))

(defla movfr2gr.d (:doc "Move FPR Doubleword to GPR")
  (set-reg gpr rd (la-get-f64 fj)))

(defla movfrh2gr.s (:doc "Move FPR High Word to GPR (Sign-Extended)")
  (set-reg gpr rd (la-word-res (ldb (byte 32 32) (reg fpr fj)))))

(defla movgr2fcsr (:doc "Move GPR to FCSR")
  (la-fcsr-write cpu fcsrd (wrap 32 (reg gpr rj))))

(defla movfcsr2gr (:doc "Move FCSR to GPR")
  (set-reg gpr rd (la-word-res (la-fcsr-read cpu fcsrs))))

(defla movfr2cf (:doc "Move FPR Bit 0 to FCC")
  (setf (aref (loongarch-fcc cpu) cd) (logand (reg fpr fj) 1)))

(defla movcf2fr (:doc "Move FCC to FPR Bit 0")
  (la-set-f64 fd (aref (loongarch-fcc cpu) cj)))

(defla movgr2cf (:doc "Move GPR Bit 0 to FCC")
  (setf (aref (loongarch-fcc cpu) cd) (logand (reg gpr rj) 1)))

(defla movcf2gr (:doc "Move FCC to GPR")
  (set-reg gpr rd (aref (loongarch-fcc cpu) cj)))

;;; ---- Floating-point loads and stores ([LAREF] 3.2.5) ----------------------

(defla fld.s (:doc "FP Load Single")
  (la-set-f32 fd (mem 32 (la-addr (+ (la-reg-u rj) imm)))))

(defla fst.s (:doc "FP Store Single")
  (set-mem 32 (la-addr (+ (la-reg-u rj) imm)) (la-get-f32 fd)))

(defla fld.d (:doc "FP Load Double")
  (la-set-f64 fd (mem 64 (la-addr (+ (la-reg-u rj) imm)))))

(defla fst.d (:doc "FP Store Double")
  (set-mem 64 (la-addr (+ (la-reg-u rj) imm)) (la-get-f64 fd)))

(defla fldx.s (:doc "FP Load Indexed Single")
  (la-set-f32 fd (mem 32 (la-addr (+ (la-reg-u rj) (la-reg-u rk))))))

(defla fldx.d (:doc "FP Load Indexed Double")
  (la-set-f64 fd (mem 64 (la-addr (+ (la-reg-u rj) (la-reg-u rk))))))

(defla fstx.s (:doc "FP Store Indexed Single")
  (set-mem 32 (la-addr (+ (la-reg-u rj) (la-reg-u rk))) (la-get-f32 fd)))

(defla fstx.d (:doc "FP Store Indexed Double")
  (set-mem 64 (la-addr (+ (la-reg-u rj) (la-reg-u rk))) (la-get-f64 fd)))

(defla fldgt.s (:doc "FP Load Single if Address Greater Than Bound")
  (if (> (reg gpr rj) (reg gpr rk))
      (la-set-f32 fd (mem 32 (reg gpr rj)))
      (raise :bce)))

(defla fldgt.d (:doc "FP Load Double if Address Greater Than Bound")
  (if (> (reg gpr rj) (reg gpr rk))
      (la-set-f64 fd (mem 64 (reg gpr rj)))
      (raise :bce)))

(defla fldle.s (:doc "FP Load Single if Address Less or Equal Bound")
  (if (<= (reg gpr rj) (reg gpr rk))
      (la-set-f32 fd (mem 32 (reg gpr rj)))
      (raise :bce)))

(defla fldle.d (:doc "FP Load Double if Address Less or Equal Bound")
  (if (<= (reg gpr rj) (reg gpr rk))
      (la-set-f64 fd (mem 64 (reg gpr rj)))
      (raise :bce)))

(defla fstgt.s (:doc "FP Store Single if Address Greater Than Bound")
  (if (> (reg gpr rj) (reg gpr rk))
      (set-mem 32 (reg gpr rj) (la-get-f32 fd))
      (raise :bce)))

(defla fstgt.d (:doc "FP Store Double if Address Greater Than Bound")
  (if (> (reg gpr rj) (reg gpr rk))
      (set-mem 64 (reg gpr rj) (la-get-f64 fd))
      (raise :bce)))

(defla fstle.s (:doc "FP Store Single if Address Less or Equal Bound")
  (if (<= (reg gpr rj) (reg gpr rk))
      (set-mem 32 (reg gpr rj) (la-get-f32 fd))
      (raise :bce)))

(defla fstle.d (:doc "FP Store Double if Address Less or Equal Bound")
  (if (<= (reg gpr rj) (reg gpr rk))
      (set-mem 64 (reg gpr rj) (la-get-f64 fd))
      (raise :bce)))
