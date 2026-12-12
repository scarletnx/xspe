;;;; alu.lisp - AMD R700 ALU OP2 & OP3 semantics and VLIW5 instruction-group / clause executor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements [R700ISA] Chapter 4 ("ALU Clauses") and Section 9.2 ("ALU Instructions"):
;;;;   - Full 32-bit and 64-bit (double-precision) OP2 and OP3 ALU semantics using CORE IEEE 754
;;;;     primitives (src/core/float.lisp) and transcendentals (src/core/shade.lisp);
;;;;   - DX9 non-IEEE multiply rule (0 * anything = 0) vs IEEE multiply (MUL / MUL_IEEE, DOT4 / DOT4_IEEE,
;;;;     MULADD / MULADD_IEEE, MUL_LIT);
;;;;   - Hardware errata verified against Mesa's r600/r700 backend:
;;;;       * SUB_INT computes src0 - src1 (the guide's Ch. 9 prose prints src1 - src0);
;;;;       * LSHR_INT shifts right (the guide prints <<);
;;;;       * SQRT_IEEE computes sqrt(src0) (the guide prints ApproximateRecipSqrt);
;;;;       * SIN and COS on R700 take normalized turns in [-0.5, +0.5], computing sin(2*pi*x) and
;;;;         cos(2*pi*x) (Mesa sfn_nir_lower_alu.cpp LowerSinCos: R600 used radians, R700+ uses turns);
;;;;       * LDEXP_64 takes the 64-bit float in src0 and the integer exponent in src1 (the guide's
;;;;         p. 9-77 prose swaps src0/src1, while its p. 9-78 example and input-modifier rules match).
;;;;   - Input modifiers (ABS before NEG on float inputs), output modifiers (OMOD *2/*4/2, CLAMP [0,1]);
;;;;   - Operand resolution across GPR[0..127], KCache KC0/KC1 (LOCK_1/LOCK_2/LOCK_LOOP_INDEX),
;;;;     DX9 C[0..255], inline constants, trailing group literals, PV.xyzw, PS, relative addressing
;;;;     via AR.xyzw and loop index aL, and Section 4.6.3 out-of-bounds rules;
;;;;   - VLIW5 instruction group execution: simultaneous read-before-write of up to 5 slots (X,Y,Z,W,Trans),
;;;;     LAST delimiter, trailing 1- or 2-qword literal slots, 4-slot reductions (DOT4, DOT4_IEEE, CUBE,
;;;;     MAX4), 2-slot and 4-slot 64-bit FP ops (ADD_64, MUL_64, MULADD_64*, FLT32_TO_FLT64,
;;;;     FLT64_TO_FLT32, FREXP_64, LDEXP_64, FRACT_64, PRED_SET*_64), Trans-over-vector write dominance,
;;;;     PV/PS writeback at end of group, predication, MOVA*, PRED_SET*, KILL*, and explicit refusal
;;;;     (+R700-STATUS-REFUSED+) for any undescribed opcode.

(in-package :isa.r700)

;;; ---- float helpers on u32 IEEE 754 bit patterns -------------------------------------------------

(defconstant +r700-f32-zero+ #x00000000)
(defconstant +r700-f32-neg-zero+ #x80000000)
(defconstant +r700-f32-half+ #x3F000000)
(defconstant +r700-f32-one+ #x3F800000)
(defconstant +r700-f32-two+ #x40000000)
(defconstant +r700-f32-four+ #x40800000)
(defconstant +r700-f32-2pi+ #x40C90FDB)
(defconstant +r700-f32-max+ #x7F7FFFFF)
(defconstant +r700-f32-neg-max+ #xFF7FFFFF)
(defconstant +r700-f32-inf+ #x7F800000)
(defconstant +r700-f32-neg-inf+ #xFF800000)
(defconstant +r700-f32-neg256+ #xC3800000)
(defconstant +r700-f32-255+ #x437F0000)

;;; ---- 64-bit double-precision float helpers ([R700ISA] Section 4.12 & Chapter 9) -----------------

(defconstant +r700-f64-zero+ #x0000000000000000)
(defconstant +r700-f64-half+ #x3FE0000000000000)
(defconstant +r700-f64-one+ #x3FF0000000000000)
(defconstant +r700-f64-two+ #x4000000000000000)
(defconstant +r700-f64-four+ #x4010000000000000)
(defconstant +r700-f64-nan+ #xFFF8000000000000)

(defun r700-pack-u64 (hi lo)
  (declare (type u32 hi lo))
  (logior (ash (the u64 hi) 32) (the u64 lo)))

(defun r700-u64-lo (v)
  (declare (type u64 v))
  (wrap 32 v))

(defun r700-u64-hi (v)
  (declare (type u64 v))
  (wrap 32 (ash v -32)))

(defun r700-f64-add (a b)
  "R700 ADD_64 core ([R700ISA] Table 9.1): DAZ inputs, IEEE RNE add, canonical NaN64, FTZ output."
  (declare (type u64 a b))
  (let ((da (fdaz :f64 a))
        (db (fdaz :f64 b)))
    (declare (type u64 da db))
    (cond ((fnan-p :f64 da) da)
          ((fnan-p :f64 db) db)
          (t (let ((r (fadd :f64 :rne da db)))
               (declare (type u64 r))
               (if (fnan-p :f64 r) +r700-f64-nan+ (fftz :f64 r)))))))

(defun r700-f64-mul (a b)
  "R700 MUL_64 core ([R700ISA] Table 9.7): DAZ inputs, IEEE RNE mul, canonical NaN64, FTZ output."
  (declare (type u64 a b))
  (let ((da (fdaz :f64 a))
        (db (fdaz :f64 b)))
    (declare (type u64 da db))
    (cond ((fnan-p :f64 da) da)
          ((fnan-p :f64 db) db)
          (t (let ((r (fmul :f64 :rne da db)))
               (declare (type u64 r))
               (if (fnan-p :f64 r) +r700-f64-nan+ (fftz :f64 r)))))))

(defun r700-f64-omod (x omod)
  (declare (type u64 x) (type u8 omod))
  (case omod
    (1 (r700-f64-mul x +r700-f64-two+))
    (2 (r700-f64-mul x +r700-f64-four+))
    (3 (r700-f64-mul x +r700-f64-half+))
    (t x)))

(defun r700-f64-clamp (x)
  "Clamp double X to [0.0, 1.0]; NaN clamps to +0.0."
  (declare (type u64 x))
  (cond ((fnan-p :f64 x) +r700-f64-zero+)
        ((= (flt :f64 x +r700-f64-zero+) 1) +r700-f64-zero+)
        ((= (flt :f64 +r700-f64-one+ x) 1) +r700-f64-one+)
        (t x)))

(defun r700-apply-dst-mod-64 (val omod clamp)
  (declare (type u64 val) (type u8 omod clamp))
  (let ((x (r700-f64-omod val omod)))
    (declare (type u64 x))
    (if (/= clamp 0) (r700-f64-clamp x) x)))

(defun r700-flt32-to-flt64 (s0)
  "R700 FLT32_TO_FLT64 ([R700ISA] p. 9-63, Table 9.2): DAZ, NaN payload propagation."
  (declare (type u32 s0))
  (let ((sign (the u64 (logand (ash s0 -31) 1)))
        (exp (logand (ash s0 -23) #xFF))
        (mant (the u64 (logand s0 #x7FFFFF))))
    (declare (type u64 sign mant) (type u32 exp))
    (cond ((= exp #xFF)
           (if (/= mant 0)
               (logior (ash sign 63) (ash (the u64 #x7FF) 52) (ash mant 29))
               (logior (ash sign 63) (ash (the u64 #x7FF) 52))))
          ((= exp 0)
           (ash sign 63))
          (t
           (logior (ash sign 63) (ash (the u64 (+ exp 896)) 52) (ash mant 29))))))

(defun r700-flt64-to-flt32 (a)
  "R700 FLT64_TO_FLT32 ([R700ISA] p. 9-65, Table 9.3): DAZ, signed quiet NaN, RNE rounding."
  (declare (type u64 a))
  (let ((sign (logand (ash a -63) 1))
        (exp (logand (ash a -52) #x7FF))
        (mant (logand a #xFFFFFFFFFFFFF)))
    (declare (type u64 sign exp mant))
    (cond ((= exp #x7FF)
           (if (/= mant 0)
               (if (/= sign 0) #xFFC00000 #x7FC00000)
               (if (/= sign 0) #xFF800000 #x7F800000)))
          ((= exp 0)
           (if (/= sign 0) #x80000000 0))
          (t (fcvt :f32 :f64 :rne a)))))

(defun r700-f64-fract (a)
  "R700 FRACT_64 ([R700ISA] p. 9-68, Table 9.4): positive fractional part in [0.0, 1.0)."
  (declare (type u64 a))
  (let ((exp (logand (ash a -52) #x7FF))
        (mant (logand a #xFFFFFFFFFFFFF)))
    (declare (type u64 exp mant))
    (cond ((= exp #x7FF) (if (/= mant 0) a +r700-f64-nan+))
          ((= exp 0) +r700-f64-zero+)
          (t (let ((r (fsub :f64 :rne a (fround-int :f64 :rdn a))))
               (declare (type u64 r))
               (if (fzero-p :f64 r) +r700-f64-zero+ r))))))

(defun r700-f64-ldexp (a exp-u32)
  "R700 LDEXP_64 ([R700ISA] p. 9-77..9-78): scale double A by 2^(signed EXP-U32)."
  (declare (type u64 a) (type u32 exp-u32))
  (let ((sign (logand (ash a -63) 1))
        (exp (logand (ash a -52) #x7FF))
        (mant (logand a #xFFFFFFFFFFFFF)))
    (declare (type u64 sign exp mant))
    (cond ((= exp #x7FF) a)
          ((= exp 0) (ash sign 63))
          (t (let ((ne (+ (the s64 exp) (the s64 (sext 32 exp-u32)))))
               (declare (type s64 ne))
               (cond ((>= ne #x7FF) (logior (ash sign 63) (ash (the u64 #x7FF) 52)))
                     ((<= ne 0) (ash sign 63))
                     (t (logior (ash sign 63) (ash (the u64 ne) 52) mant))))))))

(defun r700-f64-frexp-exp (a)
  "R700 FREXP_64 signed 32-bit exponent output ([R700ISA] p. 9-70, Table 9.5)."
  (declare (type u64 a))
  (let ((exp (logand (ash a -52) #x7FF)))
    (declare (type u64 exp))
    (cond ((= exp #x7FF) #xFFFFFFFF)
          ((= exp 0) 0)
          (t (wrap 32 (- (the s64 exp) 1022))))))

(defun r700-f64-frexp-frac (a)
  "R700 FREXP_64 double fraction output in (-1,-0.5] U [0.5,1) ([R700ISA] p. 9-70, Table 9.5)."
  (declare (type u64 a))
  (let ((sign (logand (ash a -63) 1))
        (exp (logand (ash a -52) #x7FF))
        (mant (logand a #xFFFFFFFFFFFFF)))
    (declare (type u64 sign exp mant))
    (cond ((= exp #x7FF) (if (= mant 0) +r700-f64-nan+ a))
          ((= exp 0) (ash sign 63))
          (t (logior (ash sign 63) (ash (the u64 #x3FE) 52) mant)))))

(defun r700-fmul-dx9 (a b)
  "DX9 non-IEEE multiply: 0.0 * anything = +0.0 (even infinity or NaN)."
  (declare (type u32 a b))
  (if (or (fzero-p :f32 a) (fzero-p :f32 b))
      +r700-f32-zero+
      (fmul :f32 :rne a b)))

(defun r700-fmax-dx9 (a b)
  "DX9 float max: if (a >= b) a else b."
  (declare (type u32 a b))
  (if (and (= (funord :f32 a b) 0) (= (fle :f32 b a) 1)) a b))

(defun r700-fmin-dx9 (a b)
  "DX9 float min: if (a < b) a else b."
  (declare (type u32 a b))
  (if (and (= (funord :f32 a b) 0) (= (flt :f32 a b) 1)) a b))

(defun r700-fmax-dx10 (a b)
  "DX10 float max: suppresses a single NaN (returns the non-NaN operand)."
  (declare (type u32 a b))
  (cond ((and (fnan-p :f32 a) (fnan-p :f32 b)) (fdefault-nan :f32))
        ((fnan-p :f32 a) b)
        ((fnan-p :f32 b) a)
        ((= (fle :f32 b a) 1) a)
        (t b)))

(defun r700-fmin-dx10 (a b)
  "DX10 float min: suppresses a single NaN (returns the non-NaN operand)."
  (declare (type u32 a b))
  (cond ((and (fnan-p :f32 a) (fnan-p :f32 b)) (fdefault-nan :f32))
        ((fnan-p :f32 a) b)
        ((fnan-p :f32 b) a)
        ((= (flt :f32 a b) 1) a)
        (t b)))

(defun r700-fclamp (x)
  "Clamp float X to [0.0, 1.0]; NaN clamps to 0.0."
  (declare (type u32 x))
  (cond ((fnan-p :f32 x) +r700-f32-zero+)
        ((= (flt :f32 x +r700-f32-zero+) 1) +r700-f32-zero+)
        ((= (flt :f32 +r700-f32-one+ x) 1) +r700-f32-one+)
        (t x)))

(defun r700-fomod (x omod)
  (declare (type u32 x) (type u8 omod))
  (case omod
    (1 (fmul :f32 :rne x +r700-f32-two+))
    (2 (fmul :f32 :rne x +r700-f32-four+))
    (3 (fmul :f32 :rne x +r700-f32-half+))
    (t x)))

(defun r700-apply-src-mod (val abs-bit neg-bit is-int)
  "Apply ABS then NEG to float operand VAL (no-op when IS-INT = 1)."
  (declare (type u32 val) (type u8 abs-bit neg-bit is-int))
  (if (/= is-int 0)
      val
      (let ((x val))
        (declare (type u32 x))
        (when (/= abs-bit 0) (setq x (fabs :f32 x)))
        (when (/= neg-bit 0) (setq x (fneg :f32 x)))
        x)))

(defun r700-apply-dst-mod (val omod clamp is-int)
  "Apply OMOD then CLAMP to float result VAL (no-op when IS-INT = 1)."
  (declare (type u32 val) (type u8 omod clamp is-int))
  (if (/= is-int 0)
      val
      (let ((x (r700-fomod val omod)))
        (declare (type u32 x))
        (if (/= clamp 0) (r700-fclamp x) x))))

(defun r700-clamp-inf-max (x)
  (declare (type u32 x))
  (cond ((= x +r700-f32-inf+) +r700-f32-max+)
        ((= x +r700-f32-neg-inf+) +r700-f32-neg-max+)
        (t x)))

(defun r700-clamp-inf-zero (x)
  (declare (type u32 x))
  (cond ((= x +r700-f32-inf+) +r700-f32-zero+)
        ((= x +r700-f32-neg-inf+) +r700-f32-neg-zero+)
        (t x)))

(defun r700-fexp-ieee (x)
  (declare (type u32 x))
  (if (fzero-p :f32 x) +r700-f32-one+ (fexp2 :f32 x)))

(defun r700-flog-ieee (x)
  (declare (type u32 x))
  (if (= (feq :f32 x +r700-f32-one+) 1) +r700-f32-zero+ (flog2 :f32 x)))

(defun r700-flog-clamped (x)
  (declare (type u32 x))
  (let ((r (r700-flog-ieee x)))
    (declare (type u32 r))
    (if (= r +r700-f32-neg-inf+) +r700-f32-neg-max+ r)))

(defun r700-frecip-ieee (x)
  (declare (type u32 x))
  (if (= (feq :f32 x +r700-f32-one+) 1) +r700-f32-one+ (fdiv :f32 :rne +r700-f32-one+ x)))

(defun r700-frecipsqrt-ieee (x)
  (declare (type u32 x))
  (if (= (feq :f32 x +r700-f32-one+) 1)
      +r700-f32-one+
      (fdiv :f32 :rne +r700-f32-one+ (fsqrt :f32 :rne x))))

(defun r700-fsqrt-ieee (x)
  (declare (type u32 x))
  (if (= (feq :f32 x +r700-f32-one+) 1) +r700-f32-one+ (fsqrt :f32 :rne x)))

(defun r700-fsin (x)
  "R700 SIN: input X is in normalized turns [-0.5, 0.5], computes sin(2*pi*x)."
  (declare (type u32 x))
  (cond ((fnan-p :f32 x) x)
        ((finf-p :f32 x) (fdefault-nan :f32))
        ((fzero-p :f32 x) x)
        (t (fsin :f32 (fmul :f32 :rne x +r700-f32-2pi+)))))

(defun r700-fcos (x)
  "R700 COS: input X is in normalized turns [-0.5, 0.5], computes cos(2*pi*x)."
  (declare (type u32 x))
  (cond ((fnan-p :f32 x) x)
        ((finf-p :f32 x) (fdefault-nan :f32))
        ((fzero-p :f32 x) +r700-f32-one+)
        (t (fcos :f32 (fmul :f32 :rne x +r700-f32-2pi+)))))

(defun r700-mul-lit (s0 s1 s2)
  "OP3_INST_MUL_LIT core ([R700ISA] Section 9.2): DX9 lighting helper."
  (declare (type u32 s0 s1 s2))
  (if (or (= s1 +r700-f32-neg-max+)
          (= s1 +r700-f32-neg-inf+)
          (fnan-p :f32 s1)
          (fnan-p :f32 s2)
          (= (fle :f32 s2 +r700-f32-zero+) 1))
      +r700-f32-neg-max+
      (r700-fmul-dx9 s0 s1)))

(defun r700-mova-clamp-f (x)
  "Clamp integral float X to [-256, 255] per MOVA / MOVA_FLOOR (out of range -> -256)."
  (declare (type u32 x))
  (if (or (fnan-p :f32 x)
          (= (flt :f32 x +r700-f32-neg256+) 1)
          (= (flt :f32 +r700-f32-255+ x) 1))
      -256
      (fcvt-to-int :f32 :rtz x -256 255)))

(defun r700-mova-clamp-i (x)
  "Clamp signed 32-bit integer X to [-256, 255] per MOVA_INT (out of range -> -256)."
  (declare (type u32 x))
  (let ((s (sext 32 x)))
    (declare (type s32 s))
    (if (or (< s -256) (> s 255)) -256 s)))

(defun r700-recip-uint (x)
  "RECIP_UINT: unsigned fractional reciprocal floor(2^32 / x), clamped to 0xFFFFFFFF for x <= 1."
  (declare (type u32 x))
  (if (<= x 1)
      #xFFFFFFFF
      (wrap 32 (truncate (the u64 #x100000000) (the u64 x)))))

(defun r700-recip-int (x)
  "RECIP_INT: signed fractional reciprocal trunc(2^31 / x)."
  (declare (type u32 x))
  (let ((s (sext 32 x)))
    (declare (type s32 s))
    (cond ((= s 0) #x7FFFFFFF)
          ((= s 1) #x7FFFFFFF)
          ((= s -1) #x80000000)
          (t (wrap 32 (truncate (the s64 #x80000000) (the s64 s)))))))

;;; ---- ALU opcode classification (R700 slot rules & integer operand/result flags) -----------------

(defun r700-alu-trans-only-p (op3 inst)
  "1 if the ALU instruction can execute ONLY in ALU.Trans on R700 ([R700ISA] Table 4.6, Mesa r600_isa.c)."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      0
      (case inst
        ((97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 115 116 117 118 119 120 121) 1)
        (t 0))))

(defun r700-alu-vec-only-p (op3 inst)
  "1 if the ALU instruction can execute ONLY in ALU.[X,Y,Z,W] on R700 (OP3, reductions, MOVA*, 64-bit FP)."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      1
      (case inst
        ((7 21 22 23 24 27 28 29 80 81 82 83 96 122 123 124 125 126) 1)
        (t 0))))

(defun r700-alu-64-p (op3 inst)
  "1 if this is a 2-slot or 4-slot 64-bit double-precision FP instruction."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      (case inst ((8 9 10 11) 1) (t 0))
      (case inst ((7 23 27 28 29 122 123 124 125 126) 1) (t 0))))

(defun r700-alu-64-lsw-slot-p (op3 inst slot)
  "1 if SLOT of a 64-bit FP instruction carries LSW/unused sources (so float ABS/NEG must not apply)."
  (declare (type u8 op3 slot) (type u32 inst))
  (if (/= op3 0)
      (if (and (>= inst 8) (<= inst 11)) (b2i (= slot 3)) 0)
      (case inst
        (7 (b2i (/= slot 0)))
        (27 (b2i (= slot 3)))
        ((23 28 29 122 123 124 125 126) (b2i (or (= slot 1) (= slot 3))))
        (t 0))))

(defun r700-alu-reduction-p (op3 inst)
  "1 if this is a 4-slot reduction instruction (DOT4, DOT4_IEEE, CUBE, MAX4)."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      0
      (case inst ((80 81 82 83) 1) (t 0))))

(defun r700-alu-int-src-p (op3 inst)
  "1 if source operands are integer (ABS/NEG input modifiers ignored per Section 4.7.2)."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      (case inst ((28 29 30) 1) (t 0))
      (case inst
        ((24 30 31 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63
          64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 96
          108 109 112 113 114 115 116 117 118 119 120) 1)
        (t 0))))

(defun r700-alu-int-dst-p (op3 inst)
  "1 if result is integer/bitmask (OMOD/CLAMP output modifiers ignored per Section 4.9.1)."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      (case inst ((28 29 30) 1) (t 0))
      (case inst
        ((12 13 14 15 24 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63
          96 107 112 113 114 115 116 117 118 119 120 121) 1)
        (t 0))))

(defun r700-alu-pred-op-p (op3 inst)
  "1 if this OP2 instruction computes a predicate result (PRED_SET*)."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      0
      (case inst
        ((30 31 32 33 34 35 36 37 38 39 40 41 42 43 66 67 68 69 74 75 76 77 78 79 124 125 126) 1)
        (t 0))))

(defun r700-alu-kill-op-p (op3 inst)
  "1 if this OP2 instruction is a KILL* operation."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      0
      (case inst ((44 45 46 47 64 65 70 71 72 73) 1) (t 0))))

(defun r700-alu-mova-op-p (op3 inst)
  "1 if this OP2 instruction writes AR (MOVA, MOVA_FLOOR, MOVA_INT, MOVA_GPR_INT)."
  (declare (type u8 op3) (type u32 inst))
  (if (/= op3 0)
      0
      (case inst ((21 22 24 96) 1) (t 0))))

;;; ---- operand resolution & relative addressing ([R700ISA] Sections 4.6.1, 4.6.3, 4.7.1) ----------

(defun r700-rel-offset (st index-mode kind)
  "Relative index offset for KIND (0 = GPR, 1 = CFILE, 2 = KCACHE) under INDEX-MODE (Table 4.2)."
  (declare (type r700 st) (type u8 index-mode kind))
  (let ((ar (r700-ar st)))
    (cond ((= index-mode 4) (r700-al st))
          ((= kind 0)
           (case index-mode
             ((0 1 2 3 6) (aref ar 0))
             (t 0)))
          ((= kind 1)
           (case index-mode
             (0 (aref ar 0))
             (1 (aref ar 1))
             (2 (aref ar 2))
             (3 (aref ar 3))
             (t 0)))
          (t 0))))

(defun r700-read-kcache-slot (st bank mode addr rel-off slot chan)
  "Read locked KCache window SLOT (0..31) + REL-OFF; OOB or unlocked returns 0x7FFFFFFF (Section 4.6.3)."
  (declare (type r700 st) (type u8 bank mode) (type u32 addr slot chan) (type s32 rel-off))
  (if (= mode 0)
      #x7FFFFFFF
      (let* ((limit (if (= mode 1) 16 32))
             (eff (+ (the s32 slot) rel-off)))
        (declare (type s32 limit eff))
        (if (or (< eff 0) (>= eff limit))
            #x7FFFFFFF
            (let* ((line-base (if (= mode 3)
                                  (+ (the s32 addr) (ash (r700-al st) -4))
                                  (the s32 addr)))
                   (vec (+ (* line-base 16) eff)))
              (declare (type s32 line-base vec))
              (if (or (< vec 0) (>= vec +r700-kcache-bank-vecs+))
                  #x7FFFFFFF
                  (r700-kcache-get st bank (wrap 32 vec) chan)))))))

(defun r700-alu-read-src (st sel chan rel index-mode lit0 lit1 lit2 lit3)
  "Read a single 32-bit ALU source operand from pre-group state ST."
  (declare (type r700 st) (type u32 sel chan lit0 lit1 lit2 lit3) (type u8 rel index-mode))
  (cond
    ((< sel 128)
     (if (= rel 0)
         (r700-gpr-get st sel chan)
         (let* ((off (r700-rel-offset st index-mode 0))
                (idx (+ (the s32 sel) off))
                (lim (the s32 (r700-gpr-count st))))
           (declare (type s32 off idx lim))
           (if (and (>= idx 0) (< idx lim))
               (r700-gpr-get st (wrap 32 idx) chan)
               (r700-gpr-get st 0 chan)))))
    ((< sel 160)
     (let ((off (if (/= rel 0) (r700-rel-offset st index-mode 2) 0)))
       (declare (type s32 off))
       (r700-read-kcache-slot st (r700-kc-bank0 st) (r700-kc-mode0 st) (r700-kc-addr0 st)
                              off (- sel 128) chan)))
    ((< sel 192)
     (let ((off (if (/= rel 0) (r700-rel-offset st index-mode 2) 0)))
       (declare (type s32 off))
       (r700-read-kcache-slot st (r700-kc-bank1 st) (r700-kc-mode1 st) (r700-kc-addr1 st)
                              off (- sel 160) chan)))
    ((>= sel 256)
     (let* ((base (- sel 256))
            (off (if (/= rel 0) (r700-rel-offset st index-mode 1) 0))
            (idx (+ (the s32 base) off)))
       (declare (type u32 base) (type s32 off idx))
       (if (and (>= idx 0) (< idx +r700-cfile-vecs+))
           (r700-cfile-get st (wrap 32 idx) chan)
           #x7FFFFFFF)))
    (t
     (case sel
       (244 #x00000000)                ; 1.0 double LSW
       (245 #x3FF00000)                ; 1.0 double MSW
       (246 #x00000000)                ; 0.5 double LSW
       (247 #x3FE00000)                ; 0.5 double MSW
       (248 +r700-f32-zero+)           ; 0.0f
       (249 +r700-f32-one+)            ; 1.0f
       (250 1)                         ; 1 int
       (251 #xFFFFFFFF)                ; -1 int
       (252 +r700-f32-half+)           ; 0.5f
       (253 (case chan (0 lit0) (1 lit1) (2 lit2) (t lit3)))
       (254 (aref (r700-pv st) (logand chan 3)))
       (255 (r700-ps st))
       (t 0)))))

(defun r700-alu-write-gpr (st dst-gpr dst-elem dst-rel index-mode val)
  "Write VAL to GPR[dst-gpr (+ rel)][dst-elem], honoring Section 4.6.3 / 4.9.2 bounds."
  (declare (type r700 st) (type u32 dst-gpr dst-elem val) (type u8 dst-rel index-mode))
  (let ((gcnt (the s32 (r700-gpr-count st)))
        (tlo (- 128 (the s32 (r700-temp-count st)))))
    (declare (type s32 gcnt tlo))
    (if (= dst-rel 0)
        (when (or (< (the s32 dst-gpr) gcnt)
                  (and (>= (the s32 dst-gpr) tlo) (< (the s32 dst-gpr) 128)))
          (r700-gpr-set st dst-gpr dst-elem val))
        (let* ((off (r700-rel-offset st index-mode 0))
               (idx (+ (the s32 dst-gpr) off)))
          (declare (type s32 off idx))
          (when (and (>= idx 0) (< idx gcnt))
            (r700-gpr-set st (wrap 32 idx) dst-elem val)))))
  nil)

(defun r700-pred-pass (pred pred-sel)
  (declare (type u8 pred pred-sel))
  (case pred-sel
    (0 1)                              ; PRED_SEL_OFF
    (2 (b2i (= pred 0)))               ; PRED_SEL_ZERO
    (3 (b2i (/= pred 0)))              ; PRED_SEL_ONE
    (t 0)))

;;; ---- multi-slot 64-bit helpers & OP2 / OP3 evaluation -------------------------------------------
;;; Returns 1 on success (result stored in OUT-ARR, optional pred/kill flag in AUX-ARR),
;;; or 0 if the opcode is undescribed or a 64-bit multi-slot instruction is malformed
;;; (caller halts with +R700-STATUS-REFUSED+).

(defun r700-find-slot (gslot nins target)
  "Find instruction index (0..NINS-1) assigned to VLIW slot TARGET (0..4), or -1 if absent."
  (declare (type (simple-array (unsigned-byte 8) (5)) gslot) (type u32 nins) (type u8 target))
  (dotimes (i nins)
    (when (= (aref gslot i) target)
      (return-from r700-find-slot (the s32 i))))
  -1)

(defun r700-slot-matches-p (gw1 idx want-op3 want-inst)
  "1 if IDX >= 0 and GW1[IDX] encodes WANT-OP3 with ALU_INST = WANT-INST."
  (declare (type (simple-array (unsigned-byte 32) (5)) gw1) (type s32 idx)
           (type u8 want-op3) (type u32 want-inst))
  (if (< idx 0)
      0
      (let* ((w1 (aref gw1 (wrap 32 idx)))
             (op3 (b2i (r700-alu-op3-p w1)))
             (inst (if (/= op3 0)
                       (r700-field alu_word1_op3 alu_inst w1)
                       (r700-field alu_word1_op2_v2 alu_inst w1))))
        (declare (type u32 w1 inst) (type u8 op3))
        (b2i (and (= op3 want-op3) (= inst want-inst))))))

(defun r700-eval-op2-scalar (st inst s0 s1 out-arr aux-arr idx nins)
  (declare (type r700 st) (type u32 inst s0 s1 idx nins)
           (type (simple-array (unsigned-byte 32) (5)) out-arr)
           (type (simple-array (unsigned-byte 8) (5)) aux-arr))
  (let ((res 0) (aux 0) (ok 1) (handled-64 0)
        (gslot (r700-grp-slot st))
        (gw1 (r700-grp-w1 st))
        (s0a (r700-grp-s0 st))
        (s1a (r700-grp-s1 st))
        (done (r700-grp-done st)))
    (declare (type u32 res) (type u8 aux ok handled-64))
    (case inst
      ;; Float arithmetic
      (0  (setq res (fadd :f32 :rne s0 s1)))                                      ; ADD
      (1  (setq res (r700-fmul-dx9 s0 s1)))                                       ; MUL
      (2  (setq res (fmul :f32 :rne s0 s1)))                                      ; MUL_IEEE
      (3  (setq res (r700-fmax-dx9 s0 s1)))                                       ; MAX
      (4  (setq res (r700-fmin-dx9 s0 s1)))                                       ; MIN
      (5  (setq res (r700-fmax-dx10 s0 s1)))                                      ; MAX_DX10
      (6  (setq res (r700-fmin-dx10 s0 s1)))                                      ; MIN_DX10
      ;; 4-slot 64-bit FREXP_64: slot0=MSW, slot1=LSW -> slot0=0, slot1=exp, slot2=frac.lo, slot3=frac.hi
      (7
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (/= slot 0)
             (setq ok 0)
             (let ((i1 (r700-find-slot gslot nins 1))
                   (i2 (r700-find-slot gslot nins 2))
                   (i3 (r700-find-slot gslot nins 3)))
               (declare (type s32 i1 i2 i3))
               (if (and (/= (r700-slot-matches-p gw1 i1 0 7) 0)
                        (/= (r700-slot-matches-p gw1 i2 0 7) 0)
                        (/= (r700-slot-matches-p gw1 i3 0 7) 0))
                   (let* ((u1 (wrap 32 i1)) (u2 (wrap 32 i2)) (u3 (wrap 32 i3))
                          (a (r700-pack-u64 (aref s0a idx) (aref s0a u1)))
                          (rexp (r700-f64-frexp-exp a))
                          (rfrac (r700-f64-frexp-frac a)))
                     (declare (type u32 u1 u2 u3 rexp) (type u64 a rfrac))
                     (setf (aref out-arr idx) 0
                           (aref out-arr u1) rexp
                           (aref out-arr u2) (r700-u64-lo rfrac)
                           (aref out-arr u3) (r700-u64-hi rfrac)
                           (aref done idx) 1 (aref done u1) 1 (aref done u2) 1 (aref done u3) 1))
                   (setq ok 0))))))
      ;; Float compares (DX9 -> 1.0f/0.0f, DX10 -> 0xFFFFFFFF/0)
      (8  (setq res (if (= (feq :f32 s0 s1) 1) +r700-f32-one+ 0)))                ; SETE
      (9  (setq res (if (= (flt :f32 s1 s0) 1) +r700-f32-one+ 0)))                ; SETGT
      (10 (setq res (if (= (fle :f32 s1 s0) 1) +r700-f32-one+ 0)))                ; SETGE
      (11 (setq res (if (or (= (funord :f32 s0 s1) 1) (= (feq :f32 s0 s1) 0))
                        +r700-f32-one+ 0)))                                       ; SETNE
      (12 (setq res (if (= (feq :f32 s0 s1) 1) #xFFFFFFFF 0)))                    ; SETE_DX10
      (13 (setq res (if (= (flt :f32 s1 s0) 1) #xFFFFFFFF 0)))                    ; SETGT_DX10
      (14 (setq res (if (= (fle :f32 s1 s0) 1) #xFFFFFFFF 0)))                    ; SETGE_DX10
      (15 (setq res (if (or (= (funord :f32 s0 s1) 1) (= (feq :f32 s0 s1) 0))
                        #xFFFFFFFF 0)))                                           ; SETNE_DX10
      ;; Float rounding & mov/nop
      (16 (setq res (fsub :f32 :rne s0 (fround-int :f32 :rdn s0))))               ; FRACT
      (17 (setq res (fround-int :f32 :rtz s0)))                                   ; TRUNC
      (18 (setq res (fround-int :f32 :rup s0)))                                   ; CEIL
      (19 (setq res (fround-int :f32 :rne s0)))                                   ; RNDNE
      (20 (setq res (fround-int :f32 :rdn s0)))                                   ; FLOOR
      (21 (setq res (wrap 32 (r700-mova-clamp-f (fround-int :f32 :rdn (fadd :f32 :rne s0 +r700-f32-half+)))))) ; MOVA
      (22 (setq res (wrap 32 (r700-mova-clamp-f (fround-int :f32 :rdn s0)))))     ; MOVA_FLOOR
      ;; 2-slot 64-bit ADD_64: even=MSW, odd=LSW -> even=LSW, odd=MSW
      (23
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (and (/= slot 0) (/= slot 2))
             (setq ok 0)
             (let ((j (r700-find-slot gslot nins (+ slot 1))))
               (declare (type s32 j))
               (if (/= (r700-slot-matches-p gw1 j 0 23) 0)
                   (let* ((uj (wrap 32 j))
                          (w1 (aref gw1 idx))
                          (omod (r700-field alu_word1_op2_v2 omod w1))
                          (clmp (r700-field alu_word1_op2_v2 clamp w1))
                          (a (r700-pack-u64 (aref s0a idx) (aref s0a uj)))
                          (b (r700-pack-u64 (aref s1a idx) (aref s1a uj)))
                          (r (r700-apply-dst-mod-64 (r700-f64-add a b) omod clmp)))
                     (declare (type u32 uj w1) (type u8 omod clmp) (type u64 a b r))
                     (setf (aref out-arr idx) (r700-u64-lo r)
                           (aref out-arr uj) (r700-u64-hi r)
                           (aref done idx) 1 (aref done uj) 1))
                   (setq ok 0))))))
      (24 (setq res (wrap 32 (r700-mova-clamp-i s0))))                            ; MOVA_INT
      (25 (setq res s0))                                                          ; MOV
      (26 (setq res 0))                                                           ; NOP
      ;; 4-slot 64-bit MUL_64: slot0..2=MSW, slot3=LSW -> slot0/2=LSW, slot1/3=MSW
      (27
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (/= slot 0)
             (setq ok 0)
             (let ((i1 (r700-find-slot gslot nins 1))
                   (i2 (r700-find-slot gslot nins 2))
                   (i3 (r700-find-slot gslot nins 3)))
               (declare (type s32 i1 i2 i3))
               (if (and (/= (r700-slot-matches-p gw1 i1 0 27) 0)
                        (/= (r700-slot-matches-p gw1 i2 0 27) 0)
                        (/= (r700-slot-matches-p gw1 i3 0 27) 0))
                   (let* ((u1 (wrap 32 i1)) (u2 (wrap 32 i2)) (u3 (wrap 32 i3))
                          (w1 (aref gw1 idx))
                          (omod (r700-field alu_word1_op2_v2 omod w1))
                          (clmp (r700-field alu_word1_op2_v2 clamp w1))
                          (a (r700-pack-u64 (aref s0a idx) (aref s0a u3)))
                          (b (r700-pack-u64 (aref s1a idx) (aref s1a u3)))
                          (r (r700-apply-dst-mod-64 (r700-f64-mul a b) omod clmp))
                          (rlo (r700-u64-lo r))
                          (rhi (r700-u64-hi r)))
                     (declare (type u32 u1 u2 u3 w1 rlo rhi) (type u8 omod clmp) (type u64 a b r))
                     (setf (aref out-arr idx) rlo (aref out-arr u1) rhi
                           (aref out-arr u2) rlo (aref out-arr u3) rhi
                           (aref done idx) 1 (aref done u1) 1 (aref done u2) 1 (aref done u3) 1))
                   (setq ok 0))))))
      ;; 2-slot 64-bit FLT64_TO_FLT32: even=MSW, odd=LSW -> even=f32, odd=0
      (28
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (and (/= slot 0) (/= slot 2))
             (setq ok 0)
             (let ((j (r700-find-slot gslot nins (+ slot 1))))
               (declare (type s32 j))
               (if (/= (r700-slot-matches-p gw1 j 0 28) 0)
                   (let* ((uj (wrap 32 j))
                          (w1 (aref gw1 idx))
                          (omod (r700-field alu_word1_op2_v2 omod w1))
                          (clmp (r700-field alu_word1_op2_v2 clamp w1))
                          (a (r700-pack-u64 (aref s0a idx) (aref s0a uj)))
                          (r32 (r700-apply-dst-mod (r700-flt64-to-flt32 a) omod clmp 0)))
                     (declare (type u32 uj w1 r32) (type u8 omod clmp) (type u64 a))
                     (setf (aref out-arr idx) r32
                           (aref out-arr uj) 0
                           (aref done idx) 1 (aref done uj) 1))
                   (setq ok 0))))))
      ;; 2-slot 64-bit FLT32_TO_FLT64: even=f32 -> even=LSW, odd=MSW
      (29
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (and (/= slot 0) (/= slot 2))
             (setq ok 0)
             (let ((j (r700-find-slot gslot nins (+ slot 1))))
               (declare (type s32 j))
               (if (/= (r700-slot-matches-p gw1 j 0 29) 0)
                   (let* ((uj (wrap 32 j))
                          (w1 (aref gw1 idx))
                          (omod (r700-field alu_word1_op2_v2 omod w1))
                          (clmp (r700-field alu_word1_op2_v2 clamp w1))
                          (r (r700-apply-dst-mod-64 (r700-flt32-to-flt64 (aref s0a idx)) omod clmp)))
                     (declare (type u32 uj w1) (type u8 omod clmp) (type u64 r))
                     (setf (aref out-arr idx) (r700-u64-lo r)
                           (aref out-arr uj) (r700-u64-hi r)
                           (aref done idx) 1 (aref done uj) 1))
                   (setq ok 0))))))
      (96 (setq res (wrap 32 (r700-mova-clamp-i s0))))                            ; MOVA_GPR_INT
      ;; Predicate ops: aux = 1 (execute) or 0 (skip), res = counter/0.0f/1.0f
      (30 (let ((p (b2i (> s0 s1))))                                              ; PRED_SETGT_UINT
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (31 (let ((p (b2i (>= s0 s1))))                                             ; PRED_SETGE_UINT
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (32 (let ((p (feq :f32 s0 s1)))                                             ; PRED_SETE
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (33 (let ((p (flt :f32 s1 s0)))                                             ; PRED_SETGT
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (34 (let ((p (fle :f32 s1 s0)))                                             ; PRED_SETGE
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (35 (let ((p (b2i (or (= (funord :f32 s0 s1) 1) (= (feq :f32 s0 s1) 0)))))  ; PRED_SETNE
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (36 (cond ((= (feq :f32 s0 +r700-f32-one+) 1)                               ; PRED_SET_INV
                 (setq aux 1 res +r700-f32-zero+))
                ((= (feq :f32 s0 +r700-f32-zero+) 1)
                 (setq aux 0 res +r700-f32-one+))
                (t (setq aux 0 res s0))))
      (37 (if (= (fle :f32 s0 s1) 1)                                              ; PRED_SET_POP
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fsub :f32 :rne s0 s1))))
      (38 (setq aux 0 res +r700-f32-max+))                                        ; PRED_SET_CLR
      (39 (if (= (feq :f32 s0 +r700-f32-zero+) 1)                                 ; PRED_SET_RESTORE
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res s0)))
      (40 (if (and (= (feq :f32 s1 +r700-f32-zero+) 1) (= (feq :f32 s0 +r700-f32-zero+) 1)) ; PRED_SETE_PUSH
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (41 (if (and (= (flt :f32 +r700-f32-zero+ s1) 1) (= (feq :f32 s0 +r700-f32-zero+) 1)) ; PRED_SETGT_PUSH
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (42 (if (and (= (fle :f32 +r700-f32-zero+ s1) 1) (= (feq :f32 s0 +r700-f32-zero+) 1)) ; PRED_SETGE_PUSH
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (43 (if (and (or (= (funord :f32 s1 +r700-f32-zero+) 1) (= (feq :f32 s1 +r700-f32-zero+) 0))
                   (= (feq :f32 s0 +r700-f32-zero+) 1))                           ; PRED_SETNE_PUSH
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      ;; Kill ops: aux = 1 if killed, res = 1.0f if killed else 0.0f
      (44 (let ((k (feq :f32 s0 s1)))                                             ; KILLE
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (45 (let ((k (flt :f32 s1 s0)))                                             ; KILLGT
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (46 (let ((k (fle :f32 s1 s0)))                                             ; KILLGE
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (47 (let ((k (b2i (or (= (funord :f32 s0 s1) 1) (= (feq :f32 s0 s1) 0)))))  ; KILLNE
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      ;; Integer & bitwise ops
      (48 (setq res (logand s0 s1)))                                              ; AND_INT
      (49 (setq res (logior s0 s1)))                                              ; OR_INT
      (50 (setq res (logxor s0 s1)))                                              ; XOR_INT
      (51 (setq res (wrap 32 (lognot s0))))                                       ; NOT_INT
      (52 (setq res (wrap 32 (+ s0 s1))))                                         ; ADD_INT
      (53 (setq res (wrap 32 (- s0 s1))))                                         ; SUB_INT (src0 - src1)
      (54 (setq res (if (>= (sext 32 s0) (sext 32 s1)) s0 s1)))                   ; MAX_INT
      (55 (setq res (if (< (sext 32 s0) (sext 32 s1)) s0 s1)))                    ; MIN_INT
      (56 (setq res (if (>= s0 s1) s0 s1)))                                       ; MAX_UINT
      (57 (setq res (if (< s0 s1) s0 s1)))                                        ; MIN_UINT
      (58 (setq res (if (= s0 s1) #xFFFFFFFF 0)))                                 ; SETE_INT
      (59 (setq res (if (> (sext 32 s0) (sext 32 s1)) #xFFFFFFFF 0)))             ; SETGT_INT
      (60 (setq res (if (>= (sext 32 s0) (sext 32 s1)) #xFFFFFFFF 0)))            ; SETGE_INT
      (61 (setq res (if (/= s0 s1) #xFFFFFFFF 0)))                                ; SETNE_INT
      (62 (setq res (if (> s0 s1) #xFFFFFFFF 0)))                                 ; SETGT_UINT
      (63 (setq res (if (>= s0 s1) #xFFFFFFFF 0)))                                ; SETGE_UINT
      (64 (let ((k (b2i (> s0 s1))))                                              ; KILLGT_UINT
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (65 (let ((k (b2i (>= s0 s1))))                                             ; KILLGE_UINT
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (66 (let ((p (b2i (= s0 s1))))                                              ; PRED_SETE_INT
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (67 (let ((p (b2i (> (sext 32 s0) (sext 32 s1)))))                          ; PRED_SETGT_INT
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (68 (let ((p (b2i (>= (sext 32 s0) (sext 32 s1)))))                         ; PRED_SETGE_INT
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (69 (let ((p (b2i (/= s0 s1))))                                             ; PRED_SETNE_INT
            (setq aux p res (if (/= p 0) +r700-f32-zero+ +r700-f32-one+))))
      (70 (let ((k (b2i (= s0 s1))))                                              ; KILLE_INT
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (71 (let ((k (b2i (> (sext 32 s0) (sext 32 s1)))))                          ; KILLGT_INT
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (72 (let ((k (b2i (>= (sext 32 s0) (sext 32 s1)))))                         ; KILLGE_INT
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (73 (let ((k (b2i (/= s0 s1))))                                             ; KILLNE_INT
            (setq aux k res (if (/= k 0) +r700-f32-one+ 0))))
      (74 (if (and (= s1 0) (= (feq :f32 s0 +r700-f32-zero+) 1))                  ; PRED_SETE_PUSH_INT
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (75 (if (and (> (sext 32 s1) 0) (= (feq :f32 s0 +r700-f32-zero+) 1))        ; PRED_SETGT_PUSH_INT
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (76 (if (and (>= (sext 32 s1) 0) (= (feq :f32 s0 +r700-f32-zero+) 1))       ; PRED_SETGE_PUSH_INT
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (77 (if (and (/= s1 0) (= (feq :f32 s0 +r700-f32-zero+) 1))                 ; PRED_SETNE_PUSH_INT
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (78 (if (and (< (sext 32 s1) 0) (= (feq :f32 s0 +r700-f32-zero+) 1))        ; PRED_SETLT_PUSH_INT
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      (79 (if (and (<= (sext 32 s1) 0) (= (feq :f32 s0 +r700-f32-zero+) 1))       ; PRED_SETLE_PUSH_INT
              (setq aux 1 res +r700-f32-zero+)
              (setq aux 0 res (fadd :f32 :rne s0 +r700-f32-one+))))
      ;; Transcendental & conversion ops
      (97  (setq res (r700-fexp-ieee s0)))                                        ; EXP_IEEE
      (98  (setq res (r700-flog-clamped s0)))                                     ; LOG_CLAMPED
      (99  (setq res (r700-flog-ieee s0)))                                        ; LOG_IEEE
      (100 (setq res (r700-clamp-inf-max (r700-frecip-ieee s0))))                 ; RECIP_CLAMPED
      (101 (setq res (r700-clamp-inf-zero (r700-frecip-ieee s0))))                ; RECIP_FF
      (102 (setq res (r700-frecip-ieee s0)))                                      ; RECIP_IEEE
      (103 (setq res (r700-clamp-inf-max (r700-frecipsqrt-ieee s0))))             ; RECIPSQRT_CLAMPED
      (104 (setq res (r700-clamp-inf-zero (r700-frecipsqrt-ieee s0))))            ; RECIPSQRT_FF
      (105 (setq res (r700-frecipsqrt-ieee s0)))                                  ; RECIPSQRT_IEEE
      (106 (setq res (r700-fsqrt-ieee s0)))                                       ; SQRT_IEEE
      (107 (setq res (wrap 32 (fcvt-to-int :f32 :rtz s0 -2147483648 2147483647)))); FLT_TO_INT
      (108 (setq res (int-to-f :f32 :rne (sext 32 s0))))                          ; INT_TO_FLT
      (109 (setq res (int-to-f :f32 :rne (the u64 s0))))                          ; UINT_TO_FLT
      (110 (setq res (r700-fsin s0)))                                             ; SIN
      (111 (setq res (r700-fcos s0)))                                             ; COS
      ;; Shifts & integer multiplies / reciprocals
      (112 (setq res (if (> s1 31)                                                ; ASHR_INT
                         (if (< (sext 32 s0) 0) #xFFFFFFFF 0)
                         (wrap 32 (ash (sext 32 s0) (- (the s32 s1)))))))
      (113 (setq res (if (> s1 31) 0 (ash s0 (- (the s32 s1))))))                 ; LSHR_INT
      (114 (setq res (if (> s1 31) 0 (wrap 32 (ash s0 (the s32 s1))))))           ; LSHL_INT
      (115 (setq res (wrap 32 (* (the s64 (sext 32 s0)) (the s64 (sext 32 s1)))))) ; MULLO_INT
      (116 (setq res (wrap 32 (ash (* (the s64 (sext 32 s0)) (the s64 (sext 32 s1))) -32)))) ; MULHI_INT
      (117 (setq res (wrap 32 (* (the u64 s0) (the u64 s1)))))                    ; MULLO_UINT
      (118 (setq res (wrap 32 (ash (* (the u64 s0) (the u64 s1)) -32))))          ; MULHI_UINT
      (119 (setq res (r700-recip-int s0)))                                        ; RECIP_INT
      (120 (setq res (r700-recip-uint s0)))                                       ; RECIP_UINT
      (121 (setq res (wrap 32 (fcvt-to-int :f32 :rtz s0 0 4294967295))))          ; FLT_TO_UINT
      ;; 2-slot 64-bit LDEXP_64: src0=double (even=MSW, odd=LSW), src1=int exp -> even=LSW, odd=MSW
      (122
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (and (/= slot 0) (/= slot 2))
             (setq ok 0)
             (let ((j (r700-find-slot gslot nins (+ slot 1))))
               (declare (type s32 j))
               (if (/= (r700-slot-matches-p gw1 j 0 122) 0)
                   (let* ((uj (wrap 32 j))
                          (w1 (aref gw1 idx))
                          (omod (r700-field alu_word1_op2_v2 omod w1))
                          (clmp (r700-field alu_word1_op2_v2 clamp w1))
                          (a (r700-pack-u64 (aref s0a idx) (aref s0a uj)))
                          (r (r700-apply-dst-mod-64 (r700-f64-ldexp a (aref s1a idx)) omod clmp)))
                     (declare (type u32 uj w1) (type u8 omod clmp) (type u64 a r))
                     (setf (aref out-arr idx) (r700-u64-lo r)
                           (aref out-arr uj) (r700-u64-hi r)
                           (aref done idx) 1 (aref done uj) 1))
                   (setq ok 0))))))
      ;; 2-slot 64-bit FRACT_64: even=MSW, odd=LSW -> even=LSW, odd=MSW
      (123
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (and (/= slot 0) (/= slot 2))
             (setq ok 0)
             (let ((j (r700-find-slot gslot nins (+ slot 1))))
               (declare (type s32 j))
               (if (/= (r700-slot-matches-p gw1 j 0 123) 0)
                   (let* ((uj (wrap 32 j))
                          (w1 (aref gw1 idx))
                          (omod (r700-field alu_word1_op2_v2 omod w1))
                          (clmp (r700-field alu_word1_op2_v2 clamp w1))
                          (a (r700-pack-u64 (aref s0a idx) (aref s0a uj)))
                          (r (r700-apply-dst-mod-64 (r700-f64-fract a) omod clmp)))
                     (declare (type u32 uj w1) (type u8 omod clmp) (type u64 a r))
                     (setf (aref out-arr idx) (r700-u64-lo r)
                           (aref out-arr uj) (r700-u64-hi r)
                           (aref done idx) 1 (aref done uj) 1))
                   (setq ok 0))))))
      ;; 2-slot 64-bit PRED_SET{GT,E,GE}_64: even=MSW, odd=LSW -> 0x0 (true/exec) or 0xFFFFFFFF (false/skip)
      ((124 125 126)
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (and (/= slot 0) (/= slot 2))
             (setq ok 0)
             (let ((j (r700-find-slot gslot nins (+ slot 1))))
               (declare (type s32 j))
               (if (/= (r700-slot-matches-p gw1 j 0 inst) 0)
                   (let* ((uj (wrap 32 j))
                          (a (fdaz :f64 (r700-pack-u64 (aref s0a idx) (aref s0a uj))))
                          (b (fdaz :f64 (r700-pack-u64 (aref s1a idx) (aref s1a uj))))
                          (p (case inst
                               (124 (flt :f64 b a))
                               (125 (feq :f64 a b))
                               (t (fle :f64 b a))))
                          (r (if (/= p 0) 0 #xFFFFFFFF)))
                     (declare (type u32 uj r) (type u64 a b) (type u8 p))
                     (setf (aref out-arr idx) r (aref out-arr uj) r
                           (aref aux-arr idx) p (aref aux-arr uj) p
                           (aref done idx) 1 (aref done uj) 1))
                   (setq ok 0))))))
      ;; Undescribed OP2 opcodes refuse explicitly
      (t (setq ok 0)))
    (when (= handled-64 0)
      (setf (aref out-arr idx) res
            (aref aux-arr idx) aux))
    ok))

(defun r700-eval-op3-scalar (st inst s0 s1 s2 out-arr idx nins)
  (declare (type r700 st) (type u32 inst s0 s1 s2 idx nins)
           (type (simple-array (unsigned-byte 32) (5)) out-arr))
  (let ((res 0) (ok 1) (handled-64 0)
        (gslot (r700-grp-slot st))
        (gw1 (r700-grp-w1 st))
        (s0a (r700-grp-s0 st))
        (s1a (r700-grp-s1 st))
        (s2a (r700-grp-s2 st))
        (done (r700-grp-done st)))
    (declare (type u32 res) (type u8 ok handled-64))
    (case inst
      ;; 4-slot 64-bit MULADD_64{,_M2,_M4,_D2}: slot0..2=MSW, slot3=LSW -> slot0/2=LSW, slot1/3=MSW
      ((8 9 10 11)
       (setq handled-64 1)
       (let ((slot (aref gslot idx)))
         (declare (type u8 slot))
         (if (/= slot 0)
             (setq ok 0)
             (let ((i1 (r700-find-slot gslot nins 1))
                   (i2 (r700-find-slot gslot nins 2))
                   (i3 (r700-find-slot gslot nins 3)))
               (declare (type s32 i1 i2 i3))
               (if (and (/= (r700-slot-matches-p gw1 i1 1 inst) 0)
                        (/= (r700-slot-matches-p gw1 i2 1 inst) 0)
                        (/= (r700-slot-matches-p gw1 i3 1 inst) 0))
                   (let* ((u1 (wrap 32 i1)) (u2 (wrap 32 i2)) (u3 (wrap 32 i3))
                          (w1 (aref gw1 idx))
                          (omod (wrap 8 (- inst 8)))
                          (clmp (r700-field alu_word1_op3 clamp w1))
                          (a (r700-pack-u64 (aref s0a idx) (aref s0a u3)))
                          (b (r700-pack-u64 (aref s1a idx) (aref s1a u3)))
                          (c (r700-pack-u64 (aref s2a idx) (aref s2a u3)))
                          (r (r700-apply-dst-mod-64 (r700-f64-add (r700-f64-mul a b) c) omod clmp))
                          (rlo (r700-u64-lo r))
                          (rhi (r700-u64-hi r)))
                     (declare (type u32 u1 u2 u3 w1 rlo rhi) (type u8 omod clmp) (type u64 a b c r))
                     (setf (aref out-arr idx) rlo (aref out-arr u1) rhi
                           (aref out-arr u2) rlo (aref out-arr u3) rhi
                           (aref done idx) 1 (aref done u1) 1 (aref done u2) 1 (aref done u3) 1))
                   (setq ok 0))))))
      ;; MUL_LIT*
      (12 (setq res (r700-mul-lit s0 s1 s2)))
      (13 (setq res (r700-fomod (r700-mul-lit s0 s1 s2) 1)))
      (14 (setq res (r700-fomod (r700-mul-lit s0 s1 s2) 2)))
      (15 (setq res (r700-fomod (r700-mul-lit s0 s1 s2) 3)))
      ;; MULADD* (DX9: 0 * anything = 0)
      (16 (setq res (fadd :f32 :rne (r700-fmul-dx9 s0 s1) s2)))
      (17 (setq res (r700-fomod (fadd :f32 :rne (r700-fmul-dx9 s0 s1) s2) 1)))
      (18 (setq res (r700-fomod (fadd :f32 :rne (r700-fmul-dx9 s0 s1) s2) 2)))
      (19 (setq res (r700-fomod (fadd :f32 :rne (r700-fmul-dx9 s0 s1) s2) 3)))
      ;; MULADD_IEEE* (non-fused IEEE mul then add)
      (20 (setq res (fadd :f32 :rne (fmul :f32 :rne s0 s1) s2)))
      (21 (setq res (r700-fomod (fadd :f32 :rne (fmul :f32 :rne s0 s1) s2) 1)))
      (22 (setq res (r700-fomod (fadd :f32 :rne (fmul :f32 :rne s0 s1) s2) 2)))
      (23 (setq res (r700-fomod (fadd :f32 :rne (fmul :f32 :rne s0 s1) s2) 3)))
      ;; Conditional selects (float & integer)
      (24 (setq res (if (= (feq :f32 s0 +r700-f32-zero+) 1) s1 s2)))              ; CNDE
      (25 (setq res (if (= (flt :f32 +r700-f32-zero+ s0) 1) s1 s2)))              ; CNDGT
      (26 (setq res (if (= (fle :f32 +r700-f32-zero+ s0) 1) s1 s2)))              ; CNDGE
      (28 (setq res (if (= s0 0) s1 s2)))                                         ; CNDE_INT
      (29 (setq res (if (> (sext 32 s0) 0) s1 s2)))                               ; CNDGT_INT
      (30 (setq res (if (>= (sext 32 s0) 0) s1 s2)))                              ; CNDGE_INT
      ;; Undescribed OP3 opcodes refuse explicitly
      (t (setq ok 0)))
    (when (= handled-64 0)
      (setf (aref out-arr idx) res))
    ok))

;;; ---- 4-slot reduction evaluation (DOT4, DOT4_IEEE, CUBE, MAX4) ----------------------------------

(defun r700-eval-cube (rx ry rz out-arr)
  "Compute R700 CUBE outputs into OUT-ARR[0..3]: X=T, Y=S, Z=2*Major, W=FaceID (0.0..5.0)."
  (declare (type u32 rx ry rz)
           (type (simple-array (unsigned-byte 32) (5)) out-arr))
  (let ((ax (fabs :f32 rx))
        (ay (fabs :f32 ry))
        (az (fabs :f32 rz))
        (tc 0) (sc 0) (ma 0) (face 0))
    (declare (type u32 ax ay az tc sc ma face))
    (cond
      ((and (= (fle :f32 ax az) 1) (= (fle :f32 ay az) 1))
       ;; Major axis Z
       (setq ma (fmul :f32 :rne rz +r700-f32-two+)
             tc (fneg :f32 ry))
       (if (= (fsign :f32 rz) 0)
           (setq sc rx face #x40800000)                  ; +Z: face 4.0
           (setq sc (fneg :f32 rx) face #x40A00000)))    ; -Z: face 5.0
      ((and (= (fle :f32 ax ay) 1) (= (flt :f32 az ay) 1))
       ;; Major axis Y
       (setq ma (fmul :f32 :rne ry +r700-f32-two+)
             sc rx)
       (if (= (fsign :f32 ry) 0)
           (setq tc rz face #x40000000)                  ; +Y: face 2.0
           (setq tc (fneg :f32 rz) face #x40400000)))    ; -Y: face 3.0
      (t
       ;; Major axis X
       (setq ma (fmul :f32 :rne rx +r700-f32-two+)
             tc (fneg :f32 ry))
       (if (= (fsign :f32 rx) 0)
           (setq sc (fneg :f32 rz) face #x00000000)      ; +X: face 0.0
           (setq sc rz face #x3F800000))))               ; -X: face 1.0
    (setf (aref out-arr 0) tc
          (aref out-arr 1) sc
          (aref out-arr 2) ma
          (aref out-arr 3) face))
  nil)

;;; ---- VLIW5 instruction group & clause runner ----------------------------------------------------

(defun r700-apply-alu-pred-cf (st cf-inst pred-val pushed-flag)
  "Apply a PRED_SET* UPDATE_EXECUTE_MASK=1 effect under CF-INST; returns updated PUSHED-FLAG."
  (declare (type r700 st) (type u32 cf-inst) (type u8 pred-val pushed-flag))
  (let ((cur-act (r700-active st)))
    (declare (type u8 cur-act))
    (case cf-inst
      (8                                                 ; CF_INST_ALU
       (when (and (= cur-act +r700-active+) (= pred-val 0))
         (setf (r700-active st) +r700-inactive-branch+)))
      ((9 15)                                            ; CF_INST_ALU_PUSH_BEFORE / ALU_ELSE_AFTER
       ;; Stack was pushed at clause entry (or here if not yet pushed); update active state
       (when (and (= cur-act +r700-active+) (= pred-val 0))
         (setf (r700-active st) +r700-inactive-branch+)))
      (13                                                ; CF_INST_ALU_CONTINUE
       (when (and (= cur-act +r700-active+) (= pred-val 0))
         (setf (r700-active st) +r700-inactive-continue+)))
      (14                                                ; CF_INST_ALU_BREAK
       (when (and (= cur-act +r700-active+) (= pred-val 0))
         (setf (r700-active st) +r700-inactive-break+)))
      (t
       (when (and (= cur-act +r700-active+) (= pred-val 0))
         (setf (r700-active st) +r700-inactive-branch+)))))
  pushed-flag)

(defun r700-exec-alu-group (st cf-inst qstart qend clause-active)
  "Execute one VLIW5 ALU instruction group starting at qword QSTART (< QEND).
   Returns the next qword index after the group (including trailing literal slots), or -1 on error."
  (declare (type r700 st) (type u32 cf-inst qstart qend) (type u8 clause-active))
  (let ((prog (r700-prog st))
        (plen (r700-prog-len st))
        (gw0 (r700-grp-w0 st))
        (gw1 (r700-grp-w1 st))
        (gslot (r700-grp-slot st))
        (s0a (r700-grp-s0 st))
        (s1a (r700-grp-s1 st))
        (s2a (r700-grp-s2 st))
        (out (r700-grp-out st))
        (aux (r700-grp-aux st))
        (used (r700-grp-used st))
        (done (r700-grp-done st))
        (nins 0) (q qstart) (max-lit -1)
        (lit0 0) (lit1 0) (lit2 0) (lit3 0))
    (declare (type u32 plen nins q lit0 lit1 lit2 lit3)
             (type s32 max-lit))
    (dotimes (k 5)
      (setf (aref used k) 0 (aref done k) 0 (aref aux k) 0 (aref out k) 0))
    ;; 1. Collect 1..5 instruction slots up to LAST = 1 and detect literal channel references
    (loop while (and (< q qend) (< nins 5))
          do (let ((dw (* q 2)))
               (declare (type u32 dw))
               (when (>= (+ dw 1) plen)
                 (r700-fault st 0 0)
                 (return-from r700-exec-alu-group -1))
               (let* ((w0 (aref prog dw))
                      (w1 (aref prog (+ dw 1)))
                      (op3 (b2i (r700-alu-op3-p w1)))
                      (last (r700-field alu_word0 last w0))
                      (sel0 (r700-field alu_word0 src0_sel w0))
                      (ch0 (r700-field alu_word0 src0_chan w0))
                      (sel1 (r700-field alu_word0 src1_sel w0))
                      (ch1 (r700-field alu_word0 src1_chan w0)))
                 (declare (type u32 w0 w1 sel0 ch0 sel1 ch1) (type u8 op3 last))
                 (setf (aref gw0 nins) w0 (aref gw1 nins) w1)
                 (when (= sel0 +r700-src-literal+)
                   (when (> (the s32 ch0) max-lit) (setq max-lit (the s32 ch0))))
                 (when (= sel1 +r700-src-literal+)
                   (when (> (the s32 ch1) max-lit) (setq max-lit (the s32 ch1))))
                 (when (/= op3 0)
                   (let ((sel2 (r700-field alu_word1_op3 src2_sel w1))
                         (ch2 (r700-field alu_word1_op3 src2_chan w1)))
                     (declare (type u32 sel2 ch2))
                     (when (= sel2 +r700-src-literal+)
                       (when (> (the s32 ch2) max-lit) (setq max-lit (the s32 ch2))))))
                 (setq nins (+ nins 1) q (+ q 1))
                 (when (/= last 0) (return)))))
    ;; 2. Fetch 0, 1, or 2 trailing 64-bit literal slots (Section 4.3 & 4.7.6)
    (when (>= max-lit 0)
      (when (or (>= q qend) (>= (+ (* q 2) 1) plen))
        (r700-fault st (aref gw0 0) (aref gw1 0))
        (return-from r700-exec-alu-group -1))
      (setq lit0 (aref prog (* q 2))
            lit1 (aref prog (+ (* q 2) 1))
            q (+ q 1)))
    (when (>= max-lit 2)
      (when (or (>= q qend) (>= (+ (* q 2) 1) plen))
        (r700-fault st (aref gw0 0) (aref gw1 0))
        (return-from r700-exec-alu-group -1))
      (setq lit2 (aref prog (* q 2))
            lit3 (aref prog (+ (* q 2) 1))
            q (+ q 1)))
    ;; If lane was inactive at clause entry, consume group and literals without modifying state
    (when (/= clause-active +r700-active+)
      (return-from r700-exec-alu-group (the s32 q)))
    ;; 3. Assign each instruction to ALU.X(0)..W(3) or ALU.Trans(4) (Section 4.4)
    (let ((pref-vec (r700-prefer-vector st)))
      (declare (type u8 pref-vec))
      (dotimes (i nins)
        (let* ((w0 (aref gw0 i))
               (w1 (aref gw1 i))
               (op3 (b2i (r700-alu-op3-p w1)))
               (inst (if (/= op3 0)
                         (r700-field alu_word1_op3 alu_inst w1)
                         (r700-field alu_word1_op2_v2 alu_inst w1)))
               (elem (if (/= op3 0)
                         (r700-field alu_word1_op3 dst_elem w1)
                         (r700-field alu_word1_op2_v2 dst_elem w1)))
               (last (r700-field alu_word0 last w0))
               (is-trans
                 (cond ((/= (r700-alu-trans-only-p op3 inst) 0) 1)
                       ((/= (r700-alu-vec-only-p op3 inst) 0) 0)
                       ((/= (aref used elem) 0) 1)
                       ((and (= pref-vec 0) (/= last 0) (= (aref used 4) 0)) 1)
                       (t 0)))
               (slot (if (/= is-trans 0) 4 elem)))
          (declare (type u32 w0 w1 inst elem) (type u8 op3 last is-trans slot))
          (setf (aref gslot i) slot
                (aref used slot) 1))))
    ;; 4. Simultaneous source read from pre-group state for every instruction in the group
    (dotimes (i nins)
      (let* ((w0 (aref gw0 i))
             (w1 (aref gw1 i))
             (op3 (b2i (r700-alu-op3-p w1)))
             (inst (if (/= op3 0)
                       (r700-field alu_word1_op3 alu_inst w1)
                       (r700-field alu_word1_op2_v2 alu_inst w1)))
             (imode (r700-field alu_word0 index_mode w0))
             (is-int (r700-alu-int-src-p op3 inst))
             (lsw64 (r700-alu-64-lsw-slot-p op3 inst (aref gslot i)))
             (no-mod0 (b2i (or (/= is-int 0) (/= lsw64 0))))
             (no-mod1 (b2i (or (/= is-int 0) (/= lsw64 0) (and (= op3 0) (= inst 122)))))
             (no-mod2 (b2i (or (/= is-int 0) (/= lsw64 0))))
             (a0 (if (= op3 0) (r700-field alu_word1_op2_v2 src0_abs w1) 0))
             (a1 (if (= op3 0) (r700-field alu_word1_op2_v2 src1_abs w1) 0))
             (r0 (r700-alu-read-src st (r700-field alu_word0 src0_sel w0)
                                    (r700-field alu_word0 src0_chan w0)
                                    (r700-field alu_word0 src0_rel w0)
                                    imode lit0 lit1 lit2 lit3))
             (r1 (r700-alu-read-src st (r700-field alu_word0 src1_sel w0)
                                    (r700-field alu_word0 src1_chan w0)
                                    (r700-field alu_word0 src1_rel w0)
                                    imode lit0 lit1 lit2 lit3))
             (r2 (if (/= op3 0)
                     (r700-alu-read-src st (r700-field alu_word1_op3 src2_sel w1)
                                        (r700-field alu_word1_op3 src2_chan w1)
                                        (r700-field alu_word1_op3 src2_rel w1)
                                        imode lit0 lit1 lit2 lit3)
                     0)))
        (declare (type u32 w0 w1 inst r0 r1 r2)
                 (type u8 op3 imode is-int lsw64 no-mod0 no-mod1 no-mod2 a0 a1))
        (setf (aref s0a i) (r700-apply-src-mod r0 a0 (r700-field alu_word0 src0_neg w0) no-mod0)
              (aref s1a i) (r700-apply-src-mod r1 a1 (r700-field alu_word0 src1_neg w0) no-mod1)
              (aref s2a i) (if (/= op3 0)
                               (r700-apply-src-mod r2 0 (r700-field alu_word1_op3 src2_neg w1) no-mod2)
                               0))))
    ;; 5. Evaluate instructions (handle 4-slot reductions first if present)
    (let ((red-done 0) (red-omod 0) (red-clamp 0)
          (red-res 0) (pre-pred (r700-pred st))
          (has-next-pred 0) (next-pred 0)
          (new-pv (r700-grp-new-pv st))
          (new-ps 0)
          (pv-keep (r700-grp-pv-keep st))
          (ps-keep 0))
      (declare (type u32 red-res new-ps)
               (type u8 red-done red-omod red-clamp pre-pred has-next-pred next-pred ps-keep))
      (dotimes (k 4) (setf (aref new-pv k) 0 (aref pv-keep k) 0))
      ;; Check if slot 0 starts a 4-slot reduction (DOT4, DOT4_IEEE, CUBE, MAX4)
      (when (>= nins 4)
        (let* ((w1-0 (aref gw1 0))
               (op3-0 (b2i (r700-alu-op3-p w1-0)))
               (inst-0 (if (= op3-0 0) (r700-field alu_word1_op2_v2 alu_inst w1-0) 0)))
          (declare (type u32 w1-0 inst-0) (type u8 op3-0))
          (when (/= (r700-alu-reduction-p op3-0 inst-0) 0)
            (setq red-done 1
                  red-omod (r700-field alu_word1_op2_v2 omod w1-0)
                  red-clamp (r700-field alu_word1_op2_v2 clamp w1-0))
            (cond
              ((= inst-0 80)                                                 ; DOT4 (DX9 mul)
               (let* ((p0 (r700-fmul-dx9 (aref s0a 0) (aref s1a 0)))
                      (p1 (r700-fmul-dx9 (aref s0a 1) (aref s1a 1)))
                      (p2 (r700-fmul-dx9 (aref s0a 2) (aref s1a 2)))
                      (p3 (r700-fmul-dx9 (aref s0a 3) (aref s1a 3)))
                      (sum (fadd :f32 :rne (fadd :f32 :rne p0 p1) (fadd :f32 :rne p2 p3))))
                 (declare (type u32 p0 p1 p2 p3 sum))
                 (setq red-res (r700-apply-dst-mod sum red-omod red-clamp 0))
                 (dotimes (k 4) (setf (aref out k) red-res))))
              ((= inst-0 81)                                                 ; DOT4_IEEE
               (let* ((p0 (fmul :f32 :rne (aref s0a 0) (aref s1a 0)))
                      (p1 (fmul :f32 :rne (aref s0a 1) (aref s1a 1)))
                      (p2 (fmul :f32 :rne (aref s0a 2) (aref s1a 2)))
                      (p3 (fmul :f32 :rne (aref s0a 3) (aref s1a 3)))
                      (sum (fadd :f32 :rne (fadd :f32 :rne p0 p1) (fadd :f32 :rne p2 p3))))
                 (declare (type u32 p0 p1 p2 p3 sum))
                 (setq red-res (r700-apply-dst-mod sum red-omod red-clamp 0))
                 (dotimes (k 4) (setf (aref out k) red-res))))
              ((= inst-0 82)                                                 ; CUBE
               ;; src0 = Rn.zzxy, src1 = Rn.yxzz -> rx = s0a[2], ry = s0a[3], rz = s0a[0]
               (r700-eval-cube (aref s0a 2) (aref s0a 3) (aref s0a 0) out)
               ;; OMOD and CLAMP apply to X,Y,Z but NOT W (FaceID) per Section 9.2
               (dotimes (k 3)
                 (setf (aref out k) (r700-apply-dst-mod (aref out k) red-omod red-clamp 0))))
              ((= inst-0 83)                                                 ; MAX4
               (let* ((m01 (r700-fmax-dx9 (aref s0a 0) (aref s0a 1)))
                      (m23 (r700-fmax-dx9 (aref s0a 2) (aref s0a 3)))
                      (m (r700-fmax-dx9 m01 m23)))
                 (declare (type u32 m01 m23 m))
                 (setq red-res (r700-apply-dst-mod m red-omod red-clamp 0))
                 (dotimes (k 4) (setf (aref out k) red-res))))))))
      ;; Evaluate all non-reduction instructions (skipping companion slots already handled by a 64-bit op)
      (dotimes (i nins)
        (when (and (or (= red-done 0) (>= i 4))
                   (= (aref done i) 0))
          (let* ((w0 (aref gw0 i))
                 (w1 (aref gw1 i))
                 (op3 (b2i (r700-alu-op3-p w1)))
                 (inst (if (/= op3 0)
                           (r700-field alu_word1_op3 alu_inst w1)
                           (r700-field alu_word1_op2_v2 alu_inst w1)))
                 (ok (if (/= op3 0)
                         (r700-eval-op3-scalar st inst (aref s0a i) (aref s1a i) (aref s2a i) out i nins)
                         (r700-eval-op2-scalar st inst (aref s0a i) (aref s1a i) out aux i nins))))
            (declare (type u32 w0 w1 inst) (type u8 op3 ok))
            (when (= ok 0)
              (r700-refuse st (r700-alu-op w1) w0 w1)
              (return-from r700-exec-alu-group -1))
            (when (= (r700-alu-64-p op3 inst) 0)
              (let ((omod (if (= op3 0) (r700-field alu_word1_op2_v2 omod w1) 0))
                    (clmp (if (/= op3 0)
                              (r700-field alu_word1_op3 clamp w1)
                              (r700-field alu_word1_op2_v2 clamp w1)))
                    (is-int (r700-alu-int-dst-p op3 inst)))
                (declare (type u8 omod clmp is-int))
                (when (and (= (r700-alu-pred-op-p op3 inst) 0)
                           (= (r700-alu-kill-op-p op3 inst) 0)
                           (= (r700-alu-mova-op-p op3 inst) 0))
                  (setf (aref out i) (r700-apply-dst-mod (aref out i) omod clmp is-int))))))))
      ;; 6. Writeback phase: vector slots (0..3) first, then Trans (4) so Trans dominates GPR writes
      (dotimes (pass 2)
        (dotimes (i nins)
          (let ((slot (aref gslot i)))
            (declare (type u8 slot))
            (when (or (and (= pass 0) (< slot 4))
                      (and (= pass 1) (= slot 4)))
              (let* ((w0 (aref gw0 i))
                     (w1 (aref gw1 i))
                     (op3 (b2i (r700-alu-op3-p w1)))
                     (inst (if (/= op3 0)
                               (r700-field alu_word1_op3 alu_inst w1)
                               (r700-field alu_word1_op2_v2 alu_inst w1)))
                     (pred-sel (r700-field alu_word0 pred_sel w0))
                     (exec-p (r700-pred-pass pre-pred pred-sel))
                     (is-nop (b2i (and (= op3 0) (= inst 26)))))
                (declare (type u32 w0 w1 inst) (type u8 op3 pred-sel exec-p is-nop))
                (cond
                  ((= exec-p 0)
                   ;; Predicated off: no GPR write, no side effect, PV/PS preserved (Section 4.10)
                   (if (< slot 4) (setf (aref pv-keep slot) 1) (setq ps-keep 1)))
                  ((/= is-nop 0)
                   ;; NOP: no GPR write, invalidates PV/PS (cleared to 0)
                   nil)
                  (t
                   (let* ((res (aref out i))
                          (dgpr (if (/= op3 0)
                                    (r700-field alu_word1_op3 dst_gpr w1)
                                    (r700-field alu_word1_op2_v2 dst_gpr w1)))
                          (delem (if (/= op3 0)
                                     (r700-field alu_word1_op3 dst_elem w1)
                                     (r700-field alu_word1_op2_v2 dst_elem w1)))
                          (drel (if (/= op3 0)
                                    (r700-field alu_word1_op3 dst_rel w1)
                                    (r700-field alu_word1_op2_v2 dst_rel w1)))
                          (wmask (if (/= op3 0) 1 (r700-field alu_word1_op2_v2 write_mask w1)))
                          (imode (r700-field alu_word0 index_mode w0)))
                     (declare (type u32 res dgpr delem) (type u8 drel wmask imode))
                     ;; Update PV/PS staging
                     (if (< slot 4)
                         (setf (aref new-pv slot) res)
                         (setq new-ps res))
                     ;; GPR write (honoring write_mask and MOVA*)
                     (when (/= wmask 0)
                       (r700-alu-write-gpr st dgpr delem drel imode res))
                     ;; Side effects: MOVA*, PRED_SET*, KILL*
                     (when (/= (r700-alu-mova-op-p op3 inst) 0)
                       (if (= inst 96)
                           (setf (aref (r700-ar st) 0) (sext 32 res))
                           (setf (aref (r700-ar st) (logand slot 3)) (sext 32 res))))
                     (when (/= (r700-alu-pred-op-p op3 inst) 0)
                       (let ((upred (r700-field alu_word1_op2_v2 update_pred w1))
                             (uexec (r700-field alu_word1_op2_v2 update_execute_mask w1))
                             (pval (aref aux i)))
                         (declare (type u8 upred uexec pval))
                         (when (/= upred 0)
                           (setq has-next-pred 1 next-pred pval))
                         (when (/= uexec 0)
                           (r700-apply-alu-pred-cf st cf-inst pval 1))))
                     (when (and (/= (r700-alu-kill-op-p op3 inst) 0)
                                (/= (aref aux i) 0)
                                (= (r700-stage st) +r700-stage-ps+))
                       (setf (r700-valid st) 0))))))))))
      ;; 7. Commit PV.xyzw, PS, and next-group predicate
      (let ((pv (r700-pv st)))
        (dotimes (k 4)
          (when (= (aref pv-keep k) 0)
            (setf (aref pv k) (aref new-pv k)))))
      (when (= ps-keep 0)
        (setf (r700-ps st) new-ps))
      (when (/= has-next-pred 0)
        (setf (r700-pred st) next-pred)))
    (the s32 q)))

(defun r700-exec-alu-clause (st cf-inst addr count kc-bank0 kc-mode0 kc-addr0 kc-bank1 kc-mode1 kc-addr1)
  "Execute an ALU clause of COUNT + 1 qword slots starting at qword ADDR."
  (declare (type r700 st) (type u32 cf-inst addr count kc-addr0 kc-addr1)
           (type u8 kc-bank0 kc-mode0 kc-bank1 kc-mode1))
  (setf (r700-kc-bank0 st) kc-bank0
        (r700-kc-mode0 st) kc-mode0
        (r700-kc-addr0 st) kc-addr0
        (r700-kc-bank1 st) kc-bank1
        (r700-kc-mode1 st) kc-mode1
        (r700-kc-addr1 st) kc-addr1)
  (let* ((clause-active (r700-active st))
         (qend (+ addr count 1))
         (q addr))
    (declare (type u8 clause-active) (type u32 qend q))
    ;; Predicate initializes to current active state at clause entry (Section 4.10)
    (setf (r700-pred st) (b2i (= clause-active +r700-active+)))
    (loop while (< q qend)
          do (let ((nq (r700-exec-alu-group st cf-inst q qend clause-active)))
               (declare (type s32 nq))
               (when (< nq 0) (return-from r700-exec-alu-clause 0))
               (setq q (wrap 32 nq)))))
  1)
