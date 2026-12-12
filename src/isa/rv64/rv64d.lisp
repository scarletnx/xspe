;;;; rv64d.lisp - RV64D double-precision floating-point semantics (32 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RVUNPRIV] chapter 12 (RV32D / RV64D).

(in-package :isa.rv64)

;;; ---- loads and stores ([RVUNPRIV] 12.3) -----------------------------------

(defrv fld (:asm "fld" fd (simm imm12) rs1) (:doc "Floating-Point Load Doubleword")
  (set-reg fpr fd (mem 64 (xaddr (+ (reg gpr rs1) (i-imm))))))

(defrv fsd (:asm "fsd" fs2 (s-off imm12hi imm12lo) rs1) (:doc "Floating-Point Store Doubleword")
  (set-mem 64 (xaddr (+ (reg gpr rs1) (s-imm))) (reg fpr fs2)))

;;; ---- fused multiply-add ([RVUNPRIV] 12.4) ---------------------------------

(defrv fmadd.d (:asm "fmadd.d" fd fs1 fs2 fs3 rm) (:doc "FP Multiply-Add Double")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1))
          (b (reg fpr fs2))
          (c (reg fpr fs3)))
      (rv-accrue-fflags cpu (fflags ffma :f64 r a b c))
      (set-reg fpr fd (ffma :f64 r a b c)))))

(defrv fmsub.d (:asm "fmsub.d" fd fs1 fs2 fs3 rm) (:doc "FP Multiply-Subtract Double")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1))
          (b (reg fpr fs2))
          (c (fneg :f64 (reg fpr fs3))))
      (rv-accrue-fflags cpu (fflags ffma :f64 r a b c))
      (set-reg fpr fd (ffma :f64 r a b c)))))

(defrv fnmsub.d (:asm "fnmsub.d" fd fs1 fs2 fs3 rm) (:doc "FP Negated Multiply-Subtract Double")
  (rv-with-rm (r rm)
    (let ((a (fneg :f64 (reg fpr fs1)))
          (b (reg fpr fs2))
          (c (reg fpr fs3)))
      (rv-accrue-fflags cpu (fflags ffma :f64 r a b c))
      (set-reg fpr fd (ffma :f64 r a b c)))))

(defrv fnmadd.d (:asm "fnmadd.d" fd fs1 fs2 fs3 rm) (:doc "FP Negated Multiply-Add Double")
  (rv-with-rm (r rm)
    (let ((a (fneg :f64 (reg fpr fs1)))
          (b (reg fpr fs2))
          (c (fneg :f64 (reg fpr fs3))))
      (rv-accrue-fflags cpu (fflags ffma :f64 r a b c))
      (set-reg fpr fd (ffma :f64 r a b c)))))

;;; ---- arithmetic ([RVUNPRIV] 12.4) -----------------------------------------

(defrv fadd.d (:asm "fadd.d" fd fs1 fs2 rm) (:doc "FP Add Double")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1))
          (b (reg fpr fs2)))
      (rv-accrue-fflags cpu (fflags fadd :f64 r a b))
      (set-reg fpr fd (fadd :f64 r a b)))))

(defrv fsub.d (:asm "fsub.d" fd fs1 fs2 rm) (:doc "FP Subtract Double")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1))
          (b (reg fpr fs2)))
      (rv-accrue-fflags cpu (fflags fsub :f64 r a b))
      (set-reg fpr fd (fsub :f64 r a b)))))

(defrv fmul.d (:asm "fmul.d" fd fs1 fs2 rm) (:doc "FP Multiply Double")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1))
          (b (reg fpr fs2)))
      (rv-accrue-fflags cpu (fflags fmul :f64 r a b))
      (set-reg fpr fd (fmul :f64 r a b)))))

(defrv fdiv.d (:asm "fdiv.d" fd fs1 fs2 rm) (:doc "FP Divide Double")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1))
          (b (reg fpr fs2)))
      (rv-accrue-fflags cpu (fflags fdiv :f64 r a b))
      (set-reg fpr fd (fdiv :f64 r a b)))))

(defrv fsqrt.d (:asm "fsqrt.d" fd fs1 rm) (:doc "FP Square Root Double")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1)))
      (rv-accrue-fflags cpu (fflags fsqrt :f64 r a))
      (set-reg fpr fd (fsqrt :f64 r a)))))

;;; ---- sign injection ([RVUNPRIV] 12.4) -------------------------------------

(defrv fsgnj.d (:asm "fsgnj.d" fd fs1 fs2) (:doc "FP Sign-Inject Double")
  (set-reg fpr fd (fcopysign :f64 (reg fpr fs1) (reg fpr fs2))))

(defrv fsgnjn.d (:asm "fsgnjn.d" fd fs1 fs2) (:doc "FP Sign-Inject-Negate Double")
  (set-reg fpr fd (fcopysign :f64 (reg fpr fs1) (fneg :f64 (reg fpr fs2)))))

(defrv fsgnjx.d (:asm "fsgnjx.d" fd fs1 fs2) (:doc "FP Sign-Inject-XOR Double")
  (set-reg fpr fd (logxor (reg fpr fs1) (logand (reg fpr fs2) #x8000000000000000))))

;;; ---- min / max ([RVUNPRIV] 12.4) ------------------------------------------

(defrv fmin.d (:asm "fmin.d" fd fs1 fs2) (:doc "FP Minimum Double")
  (let ((a (reg fpr fs1))
        (b (reg fpr fs2)))
    (when (or (fsnan-p :f64 a) (fsnan-p :f64 b))
      (rv-accrue-fflags cpu 1))
    (set-reg fpr fd
             (cond ((and (fnan-p :f64 a) (fnan-p :f64 b)) +rv-f64-qnan+)
                   ((fnan-p :f64 a) b)
                   ((fnan-p :f64 b) a)
                   (t (fminnum :f64 a b))))))

(defrv fmax.d (:asm "fmax.d" fd fs1 fs2) (:doc "FP Maximum Double")
  (let ((a (reg fpr fs1))
        (b (reg fpr fs2)))
    (when (or (fsnan-p :f64 a) (fsnan-p :f64 b))
      (rv-accrue-fflags cpu 1))
    (set-reg fpr fd
             (cond ((and (fnan-p :f64 a) (fnan-p :f64 b)) +rv-f64-qnan+)
                   ((fnan-p :f64 a) b)
                   ((fnan-p :f64 b) a)
                   (t (fmaxnum :f64 a b))))))

;;; ---- single <-> double conversions ([RVUNPRIV] 12.5) ----------------------

(defrv fcvt.s.d (:asm "fcvt.s.d" fd fs1 rm) (:doc "Convert Double to Single")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1)))
      (rv-accrue-fflags cpu (fflags fcvt :f32 :f64 r a))
      (set-reg fpr fd (rv-box-f32 (fcvt :f32 :f64 r a))))))

(defrv fcvt.d.s (:asm "fcvt.d.s" fd fs1 rm) (:doc "Convert Single to Double")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1))))
      (rv-accrue-fflags cpu (fflags fcvt :f64 :f32 r a))
      (set-reg fpr fd (fcvt :f64 :f32 r a)))))

;;; ---- comparisons and classification ([RVUNPRIV] 12.6) ---------------------

(defrv feq.d (:asm "feq.d" rd fs1 fs2) (:doc "FP Equal Double")
  (let ((a (reg fpr fs1))
        (b (reg fpr fs2)))
    (rv-accrue-fflags cpu (fflags feq :f64 a b))
    (set-reg gpr rd (feq :f64 a b))))

(defrv flt.d (:asm "flt.d" rd fs1 fs2) (:doc "FP Less Than Double")
  (let ((a (reg fpr fs1))
        (b (reg fpr fs2)))
    (when (/= (fcmp-signals :f64 :lt a b) 0)
      (rv-accrue-fflags cpu 1))
    (set-reg gpr rd (flt :f64 a b))))

(defrv fle.d (:asm "fle.d" rd fs1 fs2) (:doc "FP Less or Equal Double")
  (let ((a (reg fpr fs1))
        (b (reg fpr fs2)))
    (when (/= (fcmp-signals :f64 :le a b) 0)
      (rv-accrue-fflags cpu 1))
    (set-reg gpr rd (fle :f64 a b))))

(defrv fclass.d (:asm "fclass.d" rd fs1) (:doc "FP Classify Double")
  (let* ((a (reg fpr fs1))
         (s (fsign :f64 a)))
    (set-reg gpr rd
             (cond ((fsnan-p :f64 a) #x100)
                   ((fnan-p :f64 a) #x200)
                   ((finf-p :f64 a) (if (= s 1) #x001 #x080))
                   ((fzero-p :f64 a) (if (= s 1) #x008 #x010))
                   ((fsubnormal-p :f64 a) (if (= s 1) #x004 #x020))
                   (t (if (= s 1) #x002 #x040))))))

;;; ---- moves between integer and FP registers ([RVUNPRIV] 12.6) -------------

(defrv fmv.x.d (:asm "fmv.x.d" rd fs1) (:doc "Move Double Bits to Integer Register")
  (set-reg gpr rd (xsign64 (reg fpr fs1))))

(defrv fmv.d.x (:asm "fmv.d.x" fd rs1) (:doc "Move Integer Bits to Double Register")
  (set-reg fpr fd (wrap 64 (reg gpr rs1))))

;;; ---- conversions between double and integer ([RVUNPRIV] 12.5) -------------

(defrv fcvt.w.d (:asm "fcvt.w.d" rd fs1 rm) (:doc "Convert Double to Signed Word")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1)))
      (if (fnan-p :f64 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd #x000000007FFFFFFF))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f64 r a -2147483648 2147483647))
                 (set-reg gpr rd (xsign32 (fcvt-to-int :f64 r a -2147483648 2147483647))))))))

(defrv fcvt.wu.d (:asm "fcvt.wu.d" rd fs1 rm) (:doc "Convert Double to Unsigned Word")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1)))
      (if (fnan-p :f64 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd (xallones)))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f64 r a 0 4294967295))
                 (set-reg gpr rd (xsign32 (fcvt-to-int :f64 r a 0 4294967295))))))))

(defrv fcvt.l.d (:asm "fcvt.l.d" rd fs1 rm) (:doc "Convert Double to Signed Doubleword")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1)))
      (if (fnan-p :f64 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd #x7FFFFFFFFFFFFFFF))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f64 r a -9223372036854775808 9223372036854775807))
                 (set-reg gpr rd (xsign64 (fcvt-to-int :f64 r a -9223372036854775808 9223372036854775807))))))))

(defrv fcvt.lu.d (:asm "fcvt.lu.d" rd fs1 rm) (:doc "Convert Double to Unsigned Doubleword")
  (rv-with-rm (r rm)
    (let ((a (reg fpr fs1)))
      (if (fnan-p :f64 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd (xallones)))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f64 r a 0 18446744073709551615))
                 (set-reg gpr rd (xsign64 (fcvt-to-int :f64 r a 0 18446744073709551615))))))))

(defrv fcvt.d.w (:asm "fcvt.d.w" fd rs1 rm) (:doc "Convert Signed Word to Double")
  (rv-with-rm (r rm)
    (let ((v (sext 32 (reg gpr rs1))))
      (rv-accrue-fflags cpu (fflags int-to-f :f64 r v))
      (set-reg fpr fd (int-to-f :f64 r v)))))

(defrv fcvt.d.wu (:asm "fcvt.d.wu" fd rs1 rm) (:doc "Convert Unsigned Word to Double")
  (rv-with-rm (r rm)
    (let ((v (wrap 32 (reg gpr rs1))))
      (rv-accrue-fflags cpu (fflags int-to-f :f64 r v))
      (set-reg fpr fd (int-to-f :f64 r v)))))

(defrv fcvt.d.l (:asm "fcvt.d.l" fd rs1 rm) (:doc "Convert Signed Doubleword to Double")
  (rv-with-rm (r rm)
    (let ((v (sext 64 (wrap 64 (reg gpr rs1)))))
      (rv-accrue-fflags cpu (fflags int-to-f :f64 r v))
      (set-reg fpr fd (int-to-f :f64 r v)))))

(defrv fcvt.d.lu (:asm "fcvt.d.lu" fd rs1 rm) (:doc "Convert Unsigned Doubleword to Double")
  (rv-with-rm (r rm)
    (let ((v (wrap 64 (reg gpr rs1))))
      (rv-accrue-fflags cpu (fflags int-to-f :f64 r v))
      (set-reg fpr fd (int-to-f :f64 r v)))))
