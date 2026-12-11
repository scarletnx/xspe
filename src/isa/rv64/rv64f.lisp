;;;; rv64f.lisp - RV64F single-precision floating-point semantics (30 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RVUNPRIV] chapter 11 (RV32F / RV64F) and 12.2 (NaN-boxing in FLEN=64).

(in-package :isa.rv64)

(defmacro rv-with-rm ((var rm-expr) &body body)
  `(let ((,var (rv-rm-code cpu ,rm-expr)))
     (if (= ,var 255)
         (raise :illegal)
         (progn ,@body))))

;;; ---- loads and stores ([RVUNPRIV] 11.5) -----------------------------------

(defrv flw (:asm "flw" fd (simm imm12) rs1) (:doc "Floating-Point Load Word")
  (set-reg fpr fd (rv-box-f32 (mem 32 (+ (reg gpr rs1) (i-imm))))))

(defrv fsw (:asm "fsw" fs2 (s-off imm12hi imm12lo) rs1) (:doc "Floating-Point Store Word")
  (set-mem 32 (+ (reg gpr rs1) (s-imm)) (wrap 32 (reg fpr fs2))))

;;; ---- fused multiply-add ([RVUNPRIV] 11.6) ---------------------------------

(defrv fmadd.s (:asm "fmadd.s" fd fs1 fs2 fs3 rm) (:doc "FP Multiply-Add Single")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1)))
          (b (rv-unbox-f32 (reg fpr fs2)))
          (c (rv-unbox-f32 (reg fpr fs3))))
      (rv-accrue-fflags cpu (fflags ffma :f32 r a b c))
      (set-reg fpr fd (rv-box-f32 (ffma :f32 r a b c))))))

(defrv fmsub.s (:asm "fmsub.s" fd fs1 fs2 fs3 rm) (:doc "FP Multiply-Subtract Single")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1)))
          (b (rv-unbox-f32 (reg fpr fs2)))
          (c (fneg :f32 (rv-unbox-f32 (reg fpr fs3)))))
      (rv-accrue-fflags cpu (fflags ffma :f32 r a b c))
      (set-reg fpr fd (rv-box-f32 (ffma :f32 r a b c))))))

(defrv fnmsub.s (:asm "fnmsub.s" fd fs1 fs2 fs3 rm) (:doc "FP Negated Multiply-Subtract Single")
  (rv-with-rm (r rm)
    (let ((a (fneg :f32 (rv-unbox-f32 (reg fpr fs1))))
          (b (rv-unbox-f32 (reg fpr fs2)))
          (c (rv-unbox-f32 (reg fpr fs3))))
      (rv-accrue-fflags cpu (fflags ffma :f32 r a b c))
      (set-reg fpr fd (rv-box-f32 (ffma :f32 r a b c))))))

(defrv fnmadd.s (:asm "fnmadd.s" fd fs1 fs2 fs3 rm) (:doc "FP Negated Multiply-Add Single")
  (rv-with-rm (r rm)
    (let ((a (fneg :f32 (rv-unbox-f32 (reg fpr fs1))))
          (b (rv-unbox-f32 (reg fpr fs2)))
          (c (fneg :f32 (rv-unbox-f32 (reg fpr fs3)))))
      (rv-accrue-fflags cpu (fflags ffma :f32 r a b c))
      (set-reg fpr fd (rv-box-f32 (ffma :f32 r a b c))))))

;;; ---- arithmetic ([RVUNPRIV] 11.6) -----------------------------------------

(defrv fadd.s (:asm "fadd.s" fd fs1 fs2 rm) (:doc "FP Add Single")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1)))
          (b (rv-unbox-f32 (reg fpr fs2))))
      (rv-accrue-fflags cpu (fflags fadd :f32 r a b))
      (set-reg fpr fd (rv-box-f32 (fadd :f32 r a b))))))

(defrv fsub.s (:asm "fsub.s" fd fs1 fs2 rm) (:doc "FP Subtract Single")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1)))
          (b (rv-unbox-f32 (reg fpr fs2))))
      (rv-accrue-fflags cpu (fflags fsub :f32 r a b))
      (set-reg fpr fd (rv-box-f32 (fsub :f32 r a b))))))

(defrv fmul.s (:asm "fmul.s" fd fs1 fs2 rm) (:doc "FP Multiply Single")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1)))
          (b (rv-unbox-f32 (reg fpr fs2))))
      (rv-accrue-fflags cpu (fflags fmul :f32 r a b))
      (set-reg fpr fd (rv-box-f32 (fmul :f32 r a b))))))

(defrv fdiv.s (:asm "fdiv.s" fd fs1 fs2 rm) (:doc "FP Divide Single")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1)))
          (b (rv-unbox-f32 (reg fpr fs2))))
      (rv-accrue-fflags cpu (fflags fdiv :f32 r a b))
      (set-reg fpr fd (rv-box-f32 (fdiv :f32 r a b))))))

(defrv fsqrt.s (:asm "fsqrt.s" fd fs1 rm) (:doc "FP Square Root Single")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1))))
      (rv-accrue-fflags cpu (fflags fsqrt :f32 r a))
      (set-reg fpr fd (rv-box-f32 (fsqrt :f32 r a))))))

;;; ---- sign injection ([RVUNPRIV] 11.6) -------------------------------------

(defrv fsgnj.s (:asm "fsgnj.s" fd fs1 fs2) (:doc "FP Sign-Inject Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (set-reg fpr fd (rv-box-f32 (fcopysign :f32 a b)))))

(defrv fsgnjn.s (:asm "fsgnjn.s" fd fs1 fs2) (:doc "FP Sign-Inject-Negate Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (set-reg fpr fd (rv-box-f32 (fcopysign :f32 a (fneg :f32 b))))))

(defrv fsgnjx.s (:asm "fsgnjx.s" fd fs1 fs2) (:doc "FP Sign-Inject-XOR Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (set-reg fpr fd (rv-box-f32 (logxor a (logand b #x80000000))))))

;;; ---- min / max ([RVUNPRIV] 11.6) ------------------------------------------

(defrv fmin.s (:asm "fmin.s" fd fs1 fs2) (:doc "FP Minimum Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (when (or (fsnan-p :f32 a) (fsnan-p :f32 b))
      (rv-accrue-fflags cpu 1))
    (set-reg fpr fd
             (rv-box-f32
              (cond ((and (fnan-p :f32 a) (fnan-p :f32 b)) +rv-f32-qnan+)
                    ((fnan-p :f32 a) b)
                    ((fnan-p :f32 b) a)
                    (t (fminnum :f32 a b)))))))

(defrv fmax.s (:asm "fmax.s" fd fs1 fs2) (:doc "FP Maximum Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (when (or (fsnan-p :f32 a) (fsnan-p :f32 b))
      (rv-accrue-fflags cpu 1))
    (set-reg fpr fd
             (rv-box-f32
              (cond ((and (fnan-p :f32 a) (fnan-p :f32 b)) +rv-f32-qnan+)
                    ((fnan-p :f32 a) b)
                    ((fnan-p :f32 b) a)
                    (t (fmaxnum :f32 a b)))))))

;;; ---- comparisons and classification ([RVUNPRIV] 11.7) ---------------------

(defrv feq.s (:asm "feq.s" rd fs1 fs2) (:doc "FP Equal Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (rv-accrue-fflags cpu (fflags feq :f32 a b))
    (set-reg gpr rd (feq :f32 a b))))

(defrv flt.s (:asm "flt.s" rd fs1 fs2) (:doc "FP Less Than Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (when (/= (fcmp-signals :f32 :lt a b) 0)
      (rv-accrue-fflags cpu 1))
    (set-reg gpr rd (flt :f32 a b))))

(defrv fle.s (:asm "fle.s" rd fs1 fs2) (:doc "FP Less or Equal Single")
  (let ((a (rv-unbox-f32 (reg fpr fs1)))
        (b (rv-unbox-f32 (reg fpr fs2))))
    (when (/= (fcmp-signals :f32 :le a b) 0)
      (rv-accrue-fflags cpu 1))
    (set-reg gpr rd (fle :f32 a b))))

(defrv fclass.s (:asm "fclass.s" rd fs1) (:doc "FP Classify Single")
  (let* ((a (rv-unbox-f32 (reg fpr fs1)))
         (s (fsign :f32 a)))
    (set-reg gpr rd
             (cond ((fsnan-p :f32 a) #x100)
                   ((fnan-p :f32 a) #x200)
                   ((finf-p :f32 a) (if (= s 1) #x001 #x080))
                   ((fzero-p :f32 a) (if (= s 1) #x008 #x010))
                   ((fsubnormal-p :f32 a) (if (= s 1) #x004 #x020))
                   (t (if (= s 1) #x002 #x040))))))

;;; ---- moves between integer and FP registers ([RVUNPRIV] 11.7) -------------

(defrv fmv.x.w (:asm "fmv.x.w" rd fs1) (:doc "Move Single Bits to Integer Register")
  (set-reg gpr rd (wrap 64 (sext 32 (wrap 32 (reg fpr fs1))))))

(defrv fmv.w.x (:asm "fmv.w.x" fd rs1) (:doc "Move Integer Bits to Single Register")
  (set-reg fpr fd (rv-box-f32 (wrap 32 (reg gpr rs1)))))

;;; ---- conversions between single and integer ([RVUNPRIV] 11.7) -------------

(defrv fcvt.w.s (:asm "fcvt.w.s" rd fs1 rm) (:doc "Convert Single to Signed Word")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1))))
      (if (fnan-p :f32 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd #x000000007FFFFFFF))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f32 r a -2147483648 2147483647))
                 (set-reg gpr rd (wrap 64 (sext 32 (fcvt-to-int :f32 r a -2147483648 2147483647)))))))))

(defrv fcvt.wu.s (:asm "fcvt.wu.s" rd fs1 rm) (:doc "Convert Single to Unsigned Word")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1))))
      (if (fnan-p :f32 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd #xFFFFFFFFFFFFFFFF))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f32 r a 0 4294967295))
                 (set-reg gpr rd (wrap 64 (sext 32 (fcvt-to-int :f32 r a 0 4294967295)))))))))

(defrv fcvt.l.s (:asm "fcvt.l.s" rd fs1 rm) (:doc "Convert Single to Signed Doubleword")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1))))
      (if (fnan-p :f32 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd #x7FFFFFFFFFFFFFFF))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f32 r a -9223372036854775808 9223372036854775807))
                 (set-reg gpr rd (wrap 64 (fcvt-to-int :f32 r a -9223372036854775808 9223372036854775807))))))))

(defrv fcvt.lu.s (:asm "fcvt.lu.s" rd fs1 rm) (:doc "Convert Single to Unsigned Doubleword")
  (rv-with-rm (r rm)
    (let ((a (rv-unbox-f32 (reg fpr fs1))))
      (if (fnan-p :f32 a)
          (progn (rv-accrue-fflags cpu 1)
                 (set-reg gpr rd #xFFFFFFFFFFFFFFFF))
          (progn (rv-accrue-fflags cpu (fflags fcvt-to-int :f32 r a 0 18446744073709551615))
                 (set-reg gpr rd (wrap 64 (fcvt-to-int :f32 r a 0 18446744073709551615))))))))

(defrv fcvt.s.w (:asm "fcvt.s.w" fd rs1 rm) (:doc "Convert Signed Word to Single")
  (rv-with-rm (r rm)
    (let ((v (sext 32 (reg gpr rs1))))
      (rv-accrue-fflags cpu (fflags int-to-f :f32 r v))
      (set-reg fpr fd (rv-box-f32 (int-to-f :f32 r v))))))

(defrv fcvt.s.wu (:asm "fcvt.s.wu" fd rs1 rm) (:doc "Convert Unsigned Word to Single")
  (rv-with-rm (r rm)
    (let ((v (wrap 32 (reg gpr rs1))))
      (rv-accrue-fflags cpu (fflags int-to-f :f32 r v))
      (set-reg fpr fd (rv-box-f32 (int-to-f :f32 r v))))))

(defrv fcvt.s.l (:asm "fcvt.s.l" fd rs1 rm) (:doc "Convert Signed Doubleword to Single")
  (rv-with-rm (r rm)
    (let ((v (sext 64 (reg gpr rs1))))
      (rv-accrue-fflags cpu (fflags int-to-f :f32 r v))
      (set-reg fpr fd (rv-box-f32 (int-to-f :f32 r v))))))

(defrv fcvt.s.lu (:asm "fcvt.s.lu" fd rs1 rm) (:doc "Convert Unsigned Doubleword to Single")
  (rv-with-rm (r rm)
    (let ((v (reg gpr rs1)))
      (rv-accrue-fflags cpu (fflags int-to-f :f32 r v))
      (set-reg fpr fd (rv-box-f32 (int-to-f :f32 r v))))))
