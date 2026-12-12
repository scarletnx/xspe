;;;; fpu.lisp - LoongArch single- and double-precision floating-point semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10 chapter 3 (Floating-Point Instructions):
;;;; arithmetic, FMA, min/max/mina/maxa, abs/neg/sqrt/recip/rsqrt/frecipe/frsqrte,
;;;; fscaleb/flogb, fcopysign, fclass, fcmp.cond, conversions (fcvt, ftint*,
;;;; ffint*, frint), fmov/fsel, GPR/FPR/FCSR/FCC transfers, and FP loads/stores.

(in-package :isa.loongarch)

(defmacro la-get-f32 (idx) `(wrap 32 (reg fpr ,idx)))
(defmacro la-set-f32 (idx val) `(set-reg fpr ,idx (wrap 32 ,val)))
(defmacro la-get-f64 (idx) `(reg fpr ,idx))
(defmacro la-set-f64 (idx val) `(set-reg fpr ,idx (wrap 64 ,val)))

;;; ---- Arithmetic ([LAREF] 3.2.1.1) -----------------------------------------

(defmacro define-la-fp-bin (name fmt op doc)
  (let ((get (if (eq fmt :f32) 'la-get-f32 'la-get-f64))
        (set (if (eq fmt :f32) 'la-set-f32 'la-set-f64)))
    `(defla ,name (:doc ,doc)
       (let ((rm (la-rm-code cpu))
             (a (,get fj))
             (b (,get fk)))
         (la-accrue-fflags cpu (fflags ,op ,fmt rm a b))
         (,set fd (,op ,fmt rm a b))))))

(define-la-fp-bin fadd.s :f32 fadd "FP Add Single")
(define-la-fp-bin fadd.d :f64 fadd "FP Add Double")
(define-la-fp-bin fsub.s :f32 fsub "FP Subtract Single")
(define-la-fp-bin fsub.d :f64 fsub "FP Subtract Double")
(define-la-fp-bin fmul.s :f32 fmul "FP Multiply Single")
(define-la-fp-bin fmul.d :f64 fmul "FP Multiply Double")
(define-la-fp-bin fdiv.s :f32 fdiv "FP Divide Single")
(define-la-fp-bin fdiv.d :f64 fdiv "FP Divide Double")

;;; ---- Fused multiply-add ([LAREF] 3.2.1.2) ---------------------------------

(defmacro define-la-fma (name fmt neg-a neg-c doc)
  (let ((get (if (eq fmt :f32) 'la-get-f32 'la-get-f64))
        (set (if (eq fmt :f32) 'la-set-f32 'la-set-f64)))
    `(defla ,name (:doc ,doc)
       (let ((rm (la-rm-code cpu))
             (a ,(if neg-a `(fneg ,fmt (,get fj)) `(,get fj)))
             (b (,get fk))
             (c ,(if neg-c `(fneg ,fmt (,get fa)) `(,get fa))))
         (la-accrue-fflags cpu (fflags ffma ,fmt rm a b c))
         (,set fd (ffma ,fmt rm a b c))))))

(define-la-fma fmadd.s  :f32 nil nil "FP Fused Multiply-Add Single")
(define-la-fma fmadd.d  :f64 nil nil "FP Fused Multiply-Add Double")
(define-la-fma fmsub.s  :f32 nil t   "FP Fused Multiply-Subtract Single")
(define-la-fma fmsub.d  :f64 nil t   "FP Fused Multiply-Subtract Double")
(define-la-fma fnmadd.s :f32 t   t   "FP Fused Negated Multiply-Add Single")
(define-la-fma fnmadd.d :f64 t   t   "FP Fused Negated Multiply-Add Double")
(define-la-fma fnmsub.s :f32 t   nil "FP Fused Negated Multiply-Subtract Single")
(define-la-fma fnmsub.d :f64 t   nil "FP Fused Negated Multiply-Subtract Double")

;;; ---- Min / Max / MinA / MaxA ([LAREF] 3.2.1.3) ----------------------------

(defmacro define-la-minmax (name fmt op doc)
  (let ((get (if (eq fmt :f32) 'la-get-f32 'la-get-f64))
        (set (if (eq fmt :f32) 'la-set-f32 'la-set-f64))
        (qnan (if (eq fmt :f32) '+la-f32-qnan+ '+la-f64-qnan+)))
    `(defla ,name (:doc ,doc)
       (let ((a (,get fj))
             (b (,get fk)))
         (when (or (fsnan-p ,fmt a) (fsnan-p ,fmt b))
           (la-accrue-fflags cpu 1))
         (,set fd
               (cond ((and (fnan-p ,fmt a) (fnan-p ,fmt b)) ,qnan)
                     ((fnan-p ,fmt a) b)
                     ((fnan-p ,fmt b) a)
                     (t (,op ,fmt a b))))))))

(define-la-minmax fmax.s :f32 fmaxnum "FP Maximum Single")
(define-la-minmax fmax.d :f64 fmaxnum "FP Maximum Double")
(define-la-minmax fmin.s :f32 fminnum "FP Minimum Single")
(define-la-minmax fmin.d :f64 fminnum "FP Minimum Double")

(defmacro define-la-minmaxa (name fmt maxp doc)
  (let ((get (if (eq fmt :f32) 'la-get-f32 'la-get-f64))
        (set (if (eq fmt :f32) 'la-set-f32 'la-set-f64))
        (qnan (if (eq fmt :f32) '+la-f32-qnan+ '+la-f64-qnan+))
        (tie (if maxp 'fmaxnum 'fminnum)))
    `(defla ,name (:doc ,doc)
       (let ((a (,get fj))
             (b (,get fk)))
         (when (or (fsnan-p ,fmt a) (fsnan-p ,fmt b))
           (la-accrue-fflags cpu 1))
         (,set fd
               (cond ((and (fnan-p ,fmt a) (fnan-p ,fmt b)) ,qnan)
                     ((fnan-p ,fmt a) b)
                     ((fnan-p ,fmt b) a)
                     (t (let ((ma (fabs ,fmt a))
                              (mb (fabs ,fmt b)))
                          (cond ((= (flt ,fmt mb ma) 1) ,(if maxp 'a 'b))
                                ((= (flt ,fmt ma mb) 1) ,(if maxp 'b 'a))
                                (t (,tie ,fmt a b)))))))))))

(define-la-minmaxa fmaxa.s :f32 t   "FP Maximum Magnitude Single")
(define-la-minmaxa fmaxa.d :f64 t   "FP Maximum Magnitude Double")
(define-la-minmaxa fmina.s :f32 nil "FP Minimum Magnitude Single")
(define-la-minmaxa fmina.d :f64 nil "FP Minimum Magnitude Double")

;;; ---- Unary arithmetic, reciprocal and square root ([LAREF] 3.2.1.4) -------

(defla fabs.s (:doc "FP Absolute Value Single")
  (la-set-f32 fd (fabs :f32 (la-get-f32 fj))))

(defla fabs.d (:doc "FP Absolute Value Double")
  (la-set-f64 fd (fabs :f64 (la-get-f64 fj))))

(defla fneg.s (:doc "FP Negate Single")
  (la-set-f32 fd (fneg :f32 (la-get-f32 fj))))

(defla fneg.d (:doc "FP Negate Double")
  (la-set-f64 fd (fneg :f64 (la-get-f64 fj))))

(defla fsqrt.s (:doc "FP Square Root Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj)))
    (la-accrue-fflags cpu (fflags fsqrt :f32 rm a))
    (la-set-f32 fd (fsqrt :f32 rm a))))

(defla fsqrt.d (:doc "FP Square Root Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj)))
    (la-accrue-fflags cpu (fflags fsqrt :f64 rm a))
    (la-set-f64 fd (fsqrt :f64 rm a))))

(defla frecip.s (:doc "FP Reciprocal Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj)))
    (la-accrue-fflags cpu (fflags fdiv :f32 rm #x3F800000 a))
    (la-set-f32 fd (fdiv :f32 rm #x3F800000 a))))

(defla frecip.d (:doc "FP Reciprocal Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj)))
    (la-accrue-fflags cpu (fflags fdiv :f64 rm #x3FF0000000000000 a))
    (la-set-f64 fd (fdiv :f64 rm #x3FF0000000000000 a))))

(defla frsqrt.s (:doc "FP Reciprocal Square Root Single")
  (let* ((rm (la-rm-code cpu))
         (a (la-get-f32 fj))
         (s (fsqrt :f32 rm a))
         (sf (fflags fsqrt :f32 rm a))
         (df (fflags fdiv :f32 rm #x3F800000 s)))
    (la-accrue-fflags cpu (logior sf df))
    (la-set-f32 fd (fdiv :f32 rm #x3F800000 s))))

(defla frsqrt.d (:doc "FP Reciprocal Square Root Double")
  (let* ((rm (la-rm-code cpu))
         (a (la-get-f64 fj))
         (s (fsqrt :f64 rm a))
         (sf (fflags fsqrt :f64 rm a))
         (df (fflags fdiv :f64 rm #x3FF0000000000000 s)))
    (la-accrue-fflags cpu (logior sf df))
    (la-set-f64 fd (fdiv :f64 rm #x3FF0000000000000 s))))

(defla frecipe.s (:doc "FP Reciprocal Estimate Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj)))
    (la-accrue-fflags cpu (fflags fdiv :f32 rm #x3F800000 a))
    (la-set-f32 fd (fdiv :f32 rm #x3F800000 a))))

(defla frecipe.d (:doc "FP Reciprocal Estimate Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj)))
    (la-accrue-fflags cpu (fflags fdiv :f64 rm #x3FF0000000000000 a))
    (la-set-f64 fd (fdiv :f64 rm #x3FF0000000000000 a))))

(defla frsqrte.s (:doc "FP Reciprocal Square Root Estimate Single")
  (let* ((rm (la-rm-code cpu))
         (a (la-get-f32 fj))
         (s (fsqrt :f32 rm a))
         (sf (fflags fsqrt :f32 rm a))
         (df (fflags fdiv :f32 rm #x3F800000 s)))
    (la-accrue-fflags cpu (logior sf df))
    (la-set-f32 fd (fdiv :f32 rm #x3F800000 s))))

(defla frsqrte.d (:doc "FP Reciprocal Square Root Estimate Double")
  (let* ((rm (la-rm-code cpu))
         (a (la-get-f64 fj))
         (s (fsqrt :f64 rm a))
         (sf (fflags fsqrt :f64 rm a))
         (df (fflags fdiv :f64 rm #x3FF0000000000000 s)))
    (la-accrue-fflags cpu (logior sf df))
    (la-set-f64 fd (fdiv :f64 rm #x3FF0000000000000 s))))

;;; ---- ScaleB, LogB, CopySign, Class ([LAREF] 3.2.1.5-6) --------------------

(defla fscaleb.s (:doc "FP Scale Binary Exponent Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj))
        (n (sext 32 (la-get-f32 fk))))
    (cond ((fnan-p :f32 a)
           (when (fsnan-p :f32 a) (la-accrue-fflags cpu 1))
           (la-set-f32 fd +la-f32-qnan+))
          ((or (finf-p :f32 a) (fzero-p :f32 a))
           (la-set-f32 fd a))
          (t (let* ((clamped (cond ((> n 2048) 2048) ((< n -2048) -2048) (t n)))
                    (s (fsign :f32 a))
                    (e (+ (funit-exp :f32 a) clamped))
                    (m (fsig :f32 a)))
               (la-accrue-fflags cpu (fflags fround-parts :f32 rm s e m))
               (la-set-f32 fd (fround-parts :f32 rm s e m)))))))

(defla fscaleb.d (:doc "FP Scale Binary Exponent Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj))
        (n (sext 64 (la-get-f64 fk))))
    (cond ((fnan-p :f64 a)
           (when (fsnan-p :f64 a) (la-accrue-fflags cpu 1))
           (la-set-f64 fd +la-f64-qnan+))
          ((or (finf-p :f64 a) (fzero-p :f64 a))
           (la-set-f64 fd a))
          (t (let* ((clamped (cond ((> n 8192) 8192) ((< n -8192) -8192) (t n)))
                    (s (fsign :f64 a))
                    (e (+ (funit-exp :f64 a) clamped))
                    (m (fsig :f64 a)))
               (la-accrue-fflags cpu (fflags fround-parts :f64 rm s e m))
               (la-set-f64 fd (fround-parts :f64 rm s e m)))))))

(defla flogb.s (:doc "FP Extract Unbiased Exponent Single")
  (let ((a (la-get-f32 fj)))
    (cond ((fnan-p :f32 a)
           (when (fsnan-p :f32 a) (la-accrue-fflags cpu 1))
           (la-set-f32 fd +la-f32-qnan+))
          ((finf-p :f32 a) (la-set-f32 fd (finfinity :f32 0)))
          ((fzero-p :f32 a)
           (la-accrue-fflags cpu 2)
           (la-set-f32 fd (finfinity :f32 1)))
          (t (let* ((sig (fsig :f32 a))
                    (k (- 31 (la-clz32 (wrap 32 sig))))
                    (exp (+ (funit-exp :f32 a) k)))
               (la-set-f32 fd (int-to-f :f32 0 exp)))))))

(defla flogb.d (:doc "FP Extract Unbiased Exponent Double")
  (let ((a (la-get-f64 fj)))
    (cond ((fnan-p :f64 a)
           (when (fsnan-p :f64 a) (la-accrue-fflags cpu 1))
           (la-set-f64 fd +la-f64-qnan+))
          ((finf-p :f64 a) (la-set-f64 fd (finfinity :f64 0)))
          ((fzero-p :f64 a)
           (la-accrue-fflags cpu 2)
           (la-set-f64 fd (finfinity :f64 1)))
          (t (let* ((sig (fsig :f64 a))
                    (k (- 63 (la-clz64 sig)))
                    (exp (+ (funit-exp :f64 a) k)))
               (la-set-f64 fd (int-to-f :f64 0 exp)))))))

(defla fcopysign.s (:doc "FP Copy Sign Single")
  (la-set-f32 fd (fcopysign :f32 (la-get-f32 fj) (la-get-f32 fk))))

(defla fcopysign.d (:doc "FP Copy Sign Double")
  (la-set-f64 fd (fcopysign :f64 (la-get-f64 fj) (la-get-f64 fk))))

(defla fclass.s (:doc "FP Classify Single ([LAREF] 3.2.1.6)")
  (let* ((a (la-get-f32 fj))
         (s (fsign :f32 a)))
    (la-set-f32 fd
                (cond ((fsnan-p :f32 a) #x001)
                      ((fnan-p :f32 a) #x002)
                      ((finf-p :f32 a) (if (= s 1) #x004 #x040))
                      ((fzero-p :f32 a) (if (= s 1) #x020 #x200))
                      ((fsubnormal-p :f32 a) (if (= s 1) #x010 #x100))
                      (t (if (= s 1) #x008 #x080))))))

(defla fclass.d (:doc "FP Classify Double ([LAREF] 3.2.1.6)")
  (let* ((a (la-get-f64 fj))
         (s (fsign :f64 a)))
    (la-set-f64 fd
                (cond ((fsnan-p :f64 a) #x001)
                      ((fnan-p :f64 a) #x002)
                      ((finf-p :f64 a) (if (= s 1) #x004 #x040))
                      ((fzero-p :f64 a) (if (= s 1) #x020 #x200))
                      ((fsubnormal-p :f64 a) (if (= s 1) #x010 #x100))
                      (t (if (= s 1) #x008 #x080))))))

;;; ---- Comparisons ([LAREF] 3.2.1.7) ----------------------------------------

(defmacro define-la-fcmp (name fmt doc)
  (let ((get (if (eq fmt :f32) 'la-get-f32 'la-get-f64)))
    `(defla ,name (:doc ,doc)
       (let* ((a (,get fj))
              (b (,get fk))
              (sig (/= (logand fcond 1) 0))
              (cc (ash fcond -1))
              (un (/= (funord ,fmt a b) 0))
              (eq (= (feq ,fmt a b) 1))
              (lt (= (flt ,fmt a b) 1))
              (res (case cc
                     (0  nil)                      ; af
                     (1  lt)                       ; lt
                     (2  eq)                       ; eq
                     (3  (or lt eq))               ; le
                     (4  un)                       ; un
                     (5  (or un lt))               ; ult
                     (6  (or un eq))               ; ueq
                     (7  (or un lt eq))            ; ule
                     (8  (and (not un) (not eq)))  ; ne
                     (10 (not un))                 ; or
                     (12 (or un (not eq)))         ; une
                     (t  nil))))
         (when (or (fsnan-p ,fmt a) (fsnan-p ,fmt b) (and sig un))
           (la-accrue-fflags cpu 1))
         (setf (aref (loongarch-fcc cpu) cd) (b2i res))))))

(define-la-fcmp fcmp.cond.s :f32 "FP Compare Single")
(define-la-fcmp fcmp.cond.d :f64 "FP Compare Double")

;;; ---- Conversions ([LAREF] 3.2.2) ------------------------------------------

(defla fcvt.s.d (:doc "Convert Double to Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj)))
    (la-accrue-fflags cpu (fflags fcvt :f32 :f64 rm a))
    (la-set-f32 fd (fcvt :f32 :f64 rm a))))

(defla fcvt.d.s (:doc "Convert Single to Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj)))
    (la-accrue-fflags cpu (fflags fcvt :f64 :f32 rm a))
    (la-set-f64 fd (fcvt :f64 :f32 rm a))))

(defmacro define-la-ftint (name dst-bits fmt rm-expr doc)
  (let ((get (if (eq fmt :f32) 'la-get-f32 'la-get-f64))
        (set (if (= dst-bits 32) 'la-set-f32 'la-set-f64))
        (lo  (if (= dst-bits 32) -2147483648 -9223372036854775808))
        (hi  (if (= dst-bits 32) 2147483647  9223372036854775807)))
    `(defla ,name (:doc ,doc)
       (let ((rm ,rm-expr)
             (a (,get fj)))
         (la-accrue-fflags cpu (fflags fcvt-to-int ,fmt rm a ,lo ,hi))
         (,set fd (wrap ,dst-bits (fcvt-to-int ,fmt rm a ,lo ,hi)))))))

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
    (la-accrue-fflags cpu (fflags int-to-f :f32 rm v))
    (la-set-f32 fd (int-to-f :f32 rm v))))

(defla ffint.s.l (:doc "Convert Signed Long in FPR to Single")
  (let ((rm (la-rm-code cpu))
        (v (sext 64 (la-get-f64 fj))))
    (la-accrue-fflags cpu (fflags int-to-f :f32 rm v))
    (la-set-f32 fd (int-to-f :f32 rm v))))

(defla ffint.d.w (:doc "Convert Signed Word in FPR to Double")
  (let ((rm (la-rm-code cpu))
        (v (sext 32 (la-get-f32 fj))))
    (la-accrue-fflags cpu (fflags int-to-f :f64 rm v))
    (la-set-f64 fd (int-to-f :f64 rm v))))

(defla ffint.d.l (:doc "Convert Signed Long in FPR to Double")
  (let ((rm (la-rm-code cpu))
        (v (sext 64 (la-get-f64 fj))))
    (la-accrue-fflags cpu (fflags int-to-f :f64 rm v))
    (la-set-f64 fd (int-to-f :f64 rm v))))

(defla frint.s (:doc "FP Round to Integral Single")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f32 fj)))
    (la-accrue-fflags cpu (fflags fround-int :f32 rm a))
    (la-set-f32 fd (fround-int :f32 rm a))))

(defla frint.d (:doc "FP Round to Integral Double")
  (let ((rm (la-rm-code cpu))
        (a (la-get-f64 fj)))
    (la-accrue-fflags cpu (fflags fround-int :f64 rm a))
    (la-set-f64 fd (fround-int :f64 rm a))))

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
