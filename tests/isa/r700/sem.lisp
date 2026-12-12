;;;; sem.lisp - unit tests for R700 ALU OP2/OP3 semantics, modifiers, VLIW5 groups, KCache, MOVA, predication, refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.r700)

(defvar *fails* 0)
(defvar *checks* 0)

(defun check (what ok)
  (incf *checks*)
  (unless ok
    (incf *fails*)
    (format t "FAIL: ~A~%" what)))

(defun check-eq (what got exp)
  (incf *checks*)
  (unless (= got exp)
    (incf *fails*)
    (format t "FAIL: ~A: got #x~8,'0X, expected #x~8,'0X~%" what got exp)))

(defun check-f32-near (what got-bits exp-flt tol)
  (incf *checks*)
  (let* ((g (bits-f32 got-bits))
         (diff (abs (- g (float exp-flt 1.0)))))
    (unless (<= diff tol)
      (incf *fails*)
      (format t "FAIL: ~A: got ~F (#x~8,'0X), expected ~F (tol ~F)~%" what g got-bits exp-flt tol))))

(defparameter *st* (make-r700))

(defun run-one-alu-op2 (inst s0 s1 &key (s0-abs 0) (s1-abs 0) (s0-neg 0) (s1-neg 0)
                        (omod 0) (clamp 0) (write-mask 1))
  (let ((code (if (symbolp inst) (r700-resolve-enum 'alu_word1_op2_v2 'alu_inst inst) inst)))
    (r700-reset *st*)
    (r700-gpr-set *st* 0 0 s0)
    (r700-gpr-set *st* 1 0 s1)
    (r700-put-cf-alu *st* 0 2 0)
    (r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
    (r700-put-alu-op2 *st* 2 code 2 0 0 0 :src1-sel 1 :src1-chan 0
                      :src0-abs s0-abs :src1-abs s1-abs :src0-neg s0-neg :src1-neg s1-neg
                      :omod omod :clamp clamp :write-mask write-mask :last 1)
    (r700-run *st* 64)
    (r700-gpr-get *st* 2 0)))

(defun run-one-alu-op3 (inst s0 s1 s2 &key (s0-neg 0) (s1-neg 0) (s2-neg 0) (clamp 0))
  (let ((code (if (symbolp inst) (r700-resolve-enum 'alu_word1_op3 'alu_inst inst) inst)))
    (r700-reset *st*)
    (r700-gpr-set *st* 0 0 s0)
    (r700-gpr-set *st* 1 0 s1)
    (r700-gpr-set *st* 2 0 s2)
    (r700-put-cf-alu *st* 0 2 0)
    (r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
    (r700-put-alu-op3 *st* 2 code 3 0 0 0 1 0 2 0
                      :src0-neg s0-neg :src1-neg s1-neg :src2-neg s2-neg :clamp clamp :last 1)
    (r700-run *st* 64)
    (r700-gpr-get *st* 3 0)))

;;; ---- 1. Float arithmetic, DX9 vs IEEE rules, rounding, modifiers --------------------------------

(let ((f0 (fconst :f32 0.0))
      (f1 (fconst :f32 1.0))
      (f2 (fconst :f32 2.0))
      (f3 (fconst :f32 3.0))
      (f-2.75 (fconst :f32 -2.75))
      (f2.5 (fconst :f32 2.5))
      (f3.5 (fconst :f32 3.5))
      (finf #x7F800000)
      (fnan #x7FC00000))
  (check-eq "ADD 2+3=5" (run-one-alu-op2 'op2_inst_add f2 f3) (fconst :f32 5.0))
  (check-eq "ADD abs+neg (-|3|+2=-1)" (run-one-alu-op2 'op2_inst_add f3 f2 :s0-abs 1 :s0-neg 1) (fconst :f32 -1.0))
  (check-eq "ADD omod*2" (run-one-alu-op2 'op2_inst_add f1 f2 :omod 1) (fconst :f32 6.0))
  (check-eq "ADD omod*4" (run-one-alu-op2 'op2_inst_add f1 f2 :omod 2) (fconst :f32 12.0))
  (check-eq "ADD omod/2" (run-one-alu-op2 'op2_inst_add f1 f2 :omod 3) (fconst :f32 1.5))
  (check-eq "ADD clamp hi" (run-one-alu-op2 'op2_inst_add f1 f2 :clamp 1) f1)
  (check-eq "ADD clamp lo" (run-one-alu-op2 'op2_inst_add f-2.75 f1 :clamp 1) f0)
  (check-eq "ADD clamp NaN->0" (run-one-alu-op2 'op2_inst_add fnan f1 :clamp 1) f0)

  ;; DX9 MUL vs IEEE MUL_IEEE
  (check-eq "MUL 0*inf=0 (DX9)" (run-one-alu-op2 'op2_inst_mul f0 finf) f0)
  (check-eq "MUL 0*NaN=0 (DX9)" (run-one-alu-op2 'op2_inst_mul f0 fnan) f0)
  (check "MUL_IEEE 0*inf=NaN" (fnan-p :f32 (run-one-alu-op2 'op2_inst_mul_ieee f0 finf)))
  (check-eq "MUL_IEEE 2*3=6" (run-one-alu-op2 'op2_inst_mul_ieee f2 f3) (fconst :f32 6.0))

  ;; MAX/MIN vs DX10 NaN suppression
  (check-eq "MAX(2,3)=3" (run-one-alu-op2 'op2_inst_max f2 f3) f3)
  (check-eq "MIN(2,3)=2" (run-one-alu-op2 'op2_inst_min f2 f3) f2)
  (check-eq "MAX_DX10(NaN,3)=3" (run-one-alu-op2 'op2_inst_max_dx10 fnan f3) f3)
  (check-eq "MAX_DX10(2,NaN)=2" (run-one-alu-op2 'op2_inst_max_dx10 f2 fnan) f2)
  (check-eq "MIN_DX10(NaN,3)=3" (run-one-alu-op2 'op2_inst_min_dx10 fnan f3) f3)
  (check-eq "MIN_DX10(2,NaN)=2" (run-one-alu-op2 'op2_inst_min_dx10 f2 fnan) f2)

  ;; Rounding & MOV/NOP
  (check-eq "FLOOR(-2.75)=-3.0" (run-one-alu-op2 'op2_inst_floor f-2.75 0) (fconst :f32 -3.0))
  (check-eq "CEIL(-2.75)=-2.0" (run-one-alu-op2 'op2_inst_ceil f-2.75 0) (fconst :f32 -2.0))
  (check-eq "TRUNC(-2.75)=-2.0" (run-one-alu-op2 'op2_inst_trunc f-2.75 0) (fconst :f32 -2.0))
  (check-eq "FRACT(-2.75)=0.25" (run-one-alu-op2 'op2_inst_fract f-2.75 0) (fconst :f32 0.25))
  (check-eq "RNDNE(2.5)=2.0" (run-one-alu-op2 'op2_inst_rndne f2.5 0) f2)
  (check-eq "RNDNE(3.5)=4.0" (run-one-alu-op2 'op2_inst_rndne f3.5 0) (fconst :f32 4.0))
  (check-eq "MOV(-2.75)" (run-one-alu-op2 'op2_inst_mov f-2.75 0) f-2.75)

  ;; Float compares DX9 & DX10
  (check-eq "SETE(2,2)=1.0" (run-one-alu-op2 'op2_inst_sete f2 f2) f1)
  (check-eq "SETE(2,3)=0.0" (run-one-alu-op2 'op2_inst_sete f2 f3) f0)
  (check-eq "SETGT(3,2)=1.0" (run-one-alu-op2 'op2_inst_setgt f3 f2) f1)
  (check-eq "SETGE(2,2)=1.0" (run-one-alu-op2 'op2_inst_setge f2 f2) f1)
  (check-eq "SETNE(NaN,NaN)=1.0" (run-one-alu-op2 'op2_inst_setne fnan fnan) f1)
  (check-eq "SETE_DX10(2,2)=-1" (run-one-alu-op2 'op2_inst_sete_dx10 f2 f2) #xFFFFFFFF)
  (check-eq "SETGT_DX10(3,2)=-1" (run-one-alu-op2 'op2_inst_setgt_dx10 f3 f2) #xFFFFFFFF)
  (check-eq "SETGE_DX10(2,3)=0" (run-one-alu-op2 'op2_inst_setge_dx10 f2 f3) 0)
  (check-eq "SETNE_DX10(2,3)=-1" (run-one-alu-op2 'op2_inst_setne_dx10 f2 f3) #xFFFFFFFF))

;;; ---- 2. OP3 instructions (MULADD*, MUL_LIT*, CND*) ----------------------------------------------

(let ((f0 (fconst :f32 0.0))
      (f-1 (fconst :f32 -1.0))
      (f2 (fconst :f32 2.0))
      (f3 (fconst :f32 3.0))
      (f5 (fconst :f32 5.0))
      (finf #x7F800000))
  (check-eq "MULADD 2*3+5=11" (run-one-alu-op3 'op3_inst_muladd f2 f3 f5) (fconst :f32 11.0))
  (check-eq "MULADD 0*inf+5=5 (DX9)" (run-one-alu-op3 'op3_inst_muladd f0 finf f5) f5)
  (check-eq "MULADD_M2 (2*3+5)*2=22" (run-one-alu-op3 'op3_inst_muladd_m2 f2 f3 f5) (fconst :f32 22.0))
  (check-eq "MULADD_M4 (2*3+5)*4=44" (run-one-alu-op3 'op3_inst_muladd_m4 f2 f3 f5) (fconst :f32 44.0))
  (check-eq "MULADD_D2 (2*3+5)/2=5.5" (run-one-alu-op3 'op3_inst_muladd_d2 f2 f3 f5) (fconst :f32 5.5))
  (check "MULADD_IEEE 0*inf+5=NaN" (fnan-p :f32 (run-one-alu-op3 'op3_inst_muladd_ieee f0 finf f5)))
  (check-eq "MULADD_IEEE_D2" (run-one-alu-op3 'op3_inst_muladd_ieee_d2 f2 f3 f5 :s2-neg 1) (fconst :f32 0.5))
  (check-eq "MULADD_IEEE_M2" (run-one-alu-op3 'op3_inst_muladd_ieee_m2 f2 f3 f5) (fconst :f32 22.0))
  (check-eq "MULADD_IEEE_M4" (run-one-alu-op3 'op3_inst_muladd_ieee_m4 f2 f3 f5) (fconst :f32 44.0))
  (check-eq "MUL_LIT ok" (run-one-alu-op3 'op3_inst_mul_lit f2 f3 f5) (fconst :f32 6.0))
  (check-eq "MUL_LIT_M2" (run-one-alu-op3 'op3_inst_mul_lit_m2 f2 f3 f5) (fconst :f32 12.0))
  (check-eq "MUL_LIT_M4" (run-one-alu-op3 'op3_inst_mul_lit_m4 f2 f3 f5) (fconst :f32 24.0))
  (check-eq "MUL_LIT_D2" (run-one-alu-op3 'op3_inst_mul_lit_d2 f2 f3 f5) (fconst :f32 3.0))
  (check-eq "MUL_LIT s2<=0" (run-one-alu-op3 'op3_inst_mul_lit f2 f3 f0) #xFF7FFFFF)
  (check-eq "CNDE(0,2,3)=2" (run-one-alu-op3 'op3_inst_cnde f0 f2 f3) f2)
  (check-eq "CNDE(5,2,3)=3" (run-one-alu-op3 'op3_inst_cnde f5 f2 f3) f3)
  (check-eq "CNDGT(5,2,3)=2" (run-one-alu-op3 'op3_inst_cndgt f5 f2 f3) f2)
  (check-eq "CNDGT(0,2,3)=3" (run-one-alu-op3 'op3_inst_cndgt f0 f2 f3) f3)
  (check-eq "CNDGE(0,2,3)=2" (run-one-alu-op3 'op3_inst_cndge f0 f2 f3) f2)
  (check-eq "CNDGE(-1,2,3)=3" (run-one-alu-op3 'op3_inst_cndge f-1 f2 f3) f3)
  (check-eq "CNDE_INT(0,11,22)=11" (run-one-alu-op3 'op3_inst_cnde_int 0 11 22) 11)
  (check-eq "CNDGT_INT(-1,11,22)=22" (run-one-alu-op3 'op3_inst_cndgt_int #xFFFFFFFF 11 22) 22)
  (check-eq "CNDGE_INT(0,11,22)=11" (run-one-alu-op3 'op3_inst_cndge_int 0 11 22) 11))

;;; ---- 3. Integer, bitwise, shifts, multiplies, reciprocals, conversions --------------------------

(check-eq "ADD_INT" (run-one-alu-op2 'op2_inst_add_int 100 23) 123)
(check-eq "SUB_INT (src0-src1: 10-3=7)" (run-one-alu-op2 'op2_inst_sub_int 10 3) 7)
(check-eq "AND_INT" (run-one-alu-op2 'op2_inst_and_int #xF0F0 #x33FF) #x30F0)
(check-eq "OR_INT" (run-one-alu-op2 'op2_inst_or_int #xF000 #x000F) #xF00F)
(check-eq "XOR_INT" (run-one-alu-op2 'op2_inst_xor_int #xAAAA #xFFFF) #x5555)
(check-eq "NOT_INT" (run-one-alu-op2 'op2_inst_not_int #x00FF00FF 0) #xFF00FF00)
(check-eq "MAX_INT(-5,3)=3" (run-one-alu-op2 'op2_inst_max_int #xFFFFFFFB 3) 3)
(check-eq "MIN_INT(-5,3)=-5" (run-one-alu-op2 'op2_inst_min_int #xFFFFFFFB 3) #xFFFFFFFB)
(check-eq "MAX_UINT(-5,3)=-5u" (run-one-alu-op2 'op2_inst_max_uint #xFFFFFFFB 3) #xFFFFFFFB)
(check-eq "MIN_UINT(-5,3)=3" (run-one-alu-op2 'op2_inst_min_uint #xFFFFFFFB 3) 3)
(check-eq "SETE_INT(7,7)=-1" (run-one-alu-op2 'op2_inst_sete_int 7 7) #xFFFFFFFF)
(check-eq "SETGT_INT(-1,0)=0" (run-one-alu-op2 'op2_inst_setgt_int #xFFFFFFFF 0) 0)
(check-eq "SETGT_UINT(-1,0)=-1" (run-one-alu-op2 'op2_inst_setgt_uint #xFFFFFFFF 0) #xFFFFFFFF)
(check-eq "SETGE_INT(-5,-5)=-1" (run-one-alu-op2 'op2_inst_setge_int #xFFFFFFFB #xFFFFFFFB) #xFFFFFFFF)
(check-eq "SETNE_INT(1,2)=-1" (run-one-alu-op2 'op2_inst_setne_int 1 2) #xFFFFFFFF)
(check-eq "LSHL_INT(1,31)" (run-one-alu-op2 'op2_inst_lshl_int 1 31) #x80000000)
(check-eq "LSHL_INT(1,32)=0" (run-one-alu-op2 'op2_inst_lshl_int 1 32) 0)
(check-eq "LSHR_INT(#x80000000,31)=1" (run-one-alu-op2 'op2_inst_lshr_int #x80000000 31) 1)
(check-eq "LSHR_INT(#xFFFFFFFF,32)=0" (run-one-alu-op2 'op2_inst_lshr_int #xFFFFFFFF 32) 0)
(check-eq "ASHR_INT(#x80000000,4)" (run-one-alu-op2 'op2_inst_ashr_int #x80000000 4) #xF8000000)
(check-eq "ASHR_INT(#x80000000,32)=-1" (run-one-alu-op2 'op2_inst_ashr_int #x80000000 32) #xFFFFFFFF)
(check-eq "MULLO_INT(-3,7)=-21" (run-one-alu-op2 'op2_inst_mullo_int #xFFFFFFFD 7) #xFFFFFFEB)
(check-eq "MULHI_INT(-3,7)=-1" (run-one-alu-op2 'op2_inst_mulhi_int #xFFFFFFFD 7) #xFFFFFFFF)
(check-eq "MULLO_UINT" (run-one-alu-op2 'op2_inst_mullo_uint #x10000 #x10001) #x10000)
(check-eq "MULHI_UINT" (run-one-alu-op2 'op2_inst_mulhi_uint #x10000 #x10001) 1)
(check-eq "RECIP_UINT(4)=0x40000000" (run-one-alu-op2 'op2_inst_recip_uint 4 0) #x40000000)
(check-eq "RECIP_INT(-4)=-0x20000000" (run-one-alu-op2 'op2_inst_recip_int #xFFFFFFFC 0) #xE0000000)
(check-eq "FLT_TO_INT(-7.9)=-7" (run-one-alu-op2 'op2_inst_flt_to_int (fconst :f32 -7.9) 0) #xFFFFFFF9)
(check-eq "FLT_TO_UINT(42.8)=42" (run-one-alu-op2 'op2_inst_flt_to_uint (fconst :f32 42.8) 0) 42)
(check-eq "INT_TO_FLT(-42)" (run-one-alu-op2 'op2_inst_int_to_flt #xFFFFFFD6 0) (fconst :f32 -42.0))
(check-eq "UINT_TO_FLT(3000000000)" (run-one-alu-op2 'op2_inst_uint_to_flt 3000000000 0) (fconst :f32 3000000000.0))

;;; ---- 4. Transcendentals -------------------------------------------------------------------------

(check-f32-near "EXP_IEEE(3.0)=8.0" (run-one-alu-op2 'op2_inst_exp_ieee (fconst :f32 3.0) 0) 8.0 1e-5)
(check-eq "EXP_IEEE(0.0)=1.0" (run-one-alu-op2 'op2_inst_exp_ieee (fconst :f32 0.0) 0) (fconst :f32 1.0))
(check-f32-near "LOG_IEEE(8.0)=3.0" (run-one-alu-op2 'op2_inst_log_ieee (fconst :f32 8.0) 0) 3.0 1e-5)
(check-eq "LOG_CLAMPED(0)=-MAX" (run-one-alu-op2 'op2_inst_log_clamped 0 0) #xFF7FFFFF)
(check-eq "RECIP_IEEE(4.0)=0.25" (run-one-alu-op2 'op2_inst_recip_ieee (fconst :f32 4.0) 0) (fconst :f32 0.25))
(check-eq "RECIP_CLAMPED(0)=+MAX" (run-one-alu-op2 'op2_inst_recip_clamped 0 0) #x7F7FFFFF)
(check-eq "RECIP_FF(0)=+0.0" (run-one-alu-op2 'op2_inst_recip_ff 0 0) 0)
(check-eq "RECIPSQRT_IEEE(4.0)=0.5" (run-one-alu-op2 'op2_inst_recipsqrt_ieee (fconst :f32 4.0) 0) (fconst :f32 0.5))
(check-eq "RECIPSQRT_CLAMPED(0)=+MAX" (run-one-alu-op2 'op2_inst_recipsqrt_clamped 0 0) #x7F7FFFFF)
(check-eq "RECIPSQRT_FF(0)=+0.0" (run-one-alu-op2 'op2_inst_recipsqrt_ff 0 0) 0)
(check-eq "SQRT_IEEE(9.0)=3.0" (run-one-alu-op2 'op2_inst_sqrt_ieee (fconst :f32 9.0) 0) (fconst :f32 3.0))
(check-f32-near "SIN(0.25)=1.0" (run-one-alu-op2 'op2_inst_sin (fconst :f32 0.25) 0) 1.0 1e-5)
(check-f32-near "COS(0.5)=-1.0" (run-one-alu-op2 'op2_inst_cos (fconst :f32 0.5) 0) -1.0 1e-5)

;;; ---- 5. VLIW5 parallel execution, PV/PS, literals, Trans dominance ------------------------------

(r700-reset *st*)
(r700-gpr-set4 *st* 0 (fconst :f32 10.0) (fconst :f32 20.0) (fconst :f32 30.0) (fconst :f32 40.0))
;; ALU clause at qword 2:
;;   Group 0 (q2..q6): 4 vector slots + 1 Trans slot (5 instructions) + 2 literal slots (q7..q8):
;;     X: R0.x = R0.y (20.0)  -- simultaneous swap with Y!
;;     Y: R0.y = R0.x (10.0)
;;     Z: R0.z = lit.x + lit.z (1.5 + 2.5 = 4.0)
;;     W: R1.w = 0.5 + 1.0 (inline consts = 1.5)
;;     T: R0.x = SQRT(lit.w) (sqrt(16.0) = 4.0) -- dominates R0.x write while PV.x remains 20.0!
;;   Group 1 (q9..q10):
;;     X: R2.x = PV.x + PS (20.0 + 4.0 = 24.0)
;;     Y: R2.y = PV.z + PV.w (4.0 + 1.5 = 5.5)
;; Total slots: q2..q10 = 9 slots -> count = 8
(r700-put-cf-alu *st* 0 2 8)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_mov 0 0 0 1 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_mov 0 1 0 0 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_add 0 2 +r700-src-literal+ 0 :src1-sel +r700-src-literal+ :src1-chan 2 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_add 1 3 +r700-src-0-5+ 0 :src1-sel +r700-src-1+ :src1-chan 0 :last 0)
(r700-put-alu-op2 *st* 6 'op2_inst_sqrt_ieee 0 0 +r700-src-literal+ 3 :last 1)
;; Trailing literal slots (2 qwords: X,Y then Z,W)
(r700-prog-put64 *st* 7 (fconst :f32 1.5) (fconst :f32 0.0))
(r700-prog-put64 *st* 8 (fconst :f32 2.5) (fconst :f32 16.0))
;; Group 1 reading PV and PS from Group 0
(r700-put-alu-op2 *st* 9 'op2_inst_add 2 0 +r700-src-pv+ 0 :src1-sel +r700-src-ps+ :src1-chan 0 :last 0)
(r700-put-alu-op2 *st* 10 'op2_inst_add 2 1 +r700-src-pv+ 2 :src1-sel +r700-src-pv+ :src1-chan 3 :last 1)
(check-eq "VLIW5 run ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "VLIW5 Trans dominates R0.x (4.0)" (r700-gpr-get *st* 0 0) (fconst :f32 4.0))
(check-eq "VLIW5 simultaneous swap R0.y (10.0)" (r700-gpr-get *st* 0 1) (fconst :f32 10.0))
(check-eq "VLIW5 literal add R0.z (4.0)" (r700-gpr-get *st* 0 2) (fconst :f32 4.0))
(check-eq "VLIW5 inline const R1.w (1.5)" (r700-gpr-get *st* 1 3) (fconst :f32 1.5))
(check-eq "VLIW5 PV.x + PS = 24.0" (r700-gpr-get *st* 2 0) (fconst :f32 24.0))
(check-eq "VLIW5 PV.z + PV.w = 5.5" (r700-gpr-get *st* 2 1) (fconst :f32 5.5))

;;; ---- 6. Reductions: DOT4, DOT4_IEEE, MAX4, CUBE -------------------------------------------------

(r700-reset *st*)
(r700-gpr-set4 *st* 0 (fconst :f32 1.0) (fconst :f32 2.0) (fconst :f32 3.0) (fconst :f32 0.0))
(r700-gpr-set4 *st* 1 (fconst :f32 4.0) (fconst :f32 5.0) (fconst :f32 6.0) #x7F800000)
;; DOT4 (DX9): 1*4 + 2*5 + 3*6 + 0*inf = 4 + 10 + 18 + 0 = 32.0
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_dot4 2 0 0 0 :src1-sel 1 :src1-chan 0 :write-mask 1 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_dot4 2 1 0 1 :src1-sel 1 :src1-chan 1 :write-mask 0 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_dot4 2 2 0 2 :src1-sel 1 :src1-chan 2 :write-mask 0 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_dot4 2 3 0 3 :src1-sel 1 :src1-chan 3 :write-mask 0 :last 1)
(r700-run *st* 64)
(check-eq "DOT4 DX9 0*inf=0 -> 32.0" (r700-gpr-get *st* 2 0) (fconst :f32 32.0))

;; DOT4_IEEE (0*inf -> NaN)
(r700-reset *st*)
(r700-gpr-set4 *st* 0 (fconst :f32 1.0) (fconst :f32 2.0) (fconst :f32 3.0) (fconst :f32 0.0))
(r700-gpr-set4 *st* 1 (fconst :f32 4.0) (fconst :f32 5.0) (fconst :f32 6.0) #x7F800000)
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(dotimes (k 4)
  (r700-put-alu-op2 *st* (+ 2 k) 'op2_inst_dot4_ieee 2 k 0 k :src1-sel 1 :src1-chan k
                    :write-mask (if (= k 0) 1 0) :last (if (= k 3) 1 0)))
(r700-run *st* 64)
(check "DOT4_IEEE 0*inf -> NaN" (fnan-p :f32 (r700-gpr-get *st* 2 0)))

;; MAX4
(r700-reset *st*)
(r700-gpr-set4 *st* 0 (fconst :f32 -5.0) (fconst :f32 12.5) (fconst :f32 3.0) (fconst :f32 9.0))
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(dotimes (k 4)
  (r700-put-alu-op2 *st* (+ 2 k) 'op2_inst_max4 2 k 0 k :write-mask (if (= k 0) 1 0) :last (if (= k 3) 1 0)))
(r700-run *st* 64)
(check-eq "MAX4(-5,12.5,3,9)=12.5" (r700-gpr-get *st* 2 0) (fconst :f32 12.5))

;; CUBE: all 6 faces (+X=0, -X=1, +Y=2, -Y=3, +Z=4, -Z=5)
(dolist (fc (list (list (fconst :f32 5.0) (fconst :f32 1.0) (fconst :f32 2.0) (fconst :f32 0.0))
                  (list (fconst :f32 -5.0) (fconst :f32 1.0) (fconst :f32 2.0) (fconst :f32 1.0))
                  (list (fconst :f32 1.0) (fconst :f32 5.0) (fconst :f32 2.0) (fconst :f32 2.0))
                  (list (fconst :f32 1.0) (fconst :f32 -5.0) (fconst :f32 2.0) (fconst :f32 3.0))
                  (list (fconst :f32 1.0) (fconst :f32 2.0) (fconst :f32 5.0) (fconst :f32 4.0))
                  (list (fconst :f32 1.0) (fconst :f32 2.0) (fconst :f32 -5.0) (fconst :f32 5.0))))
  (r700-reset *st*)
  (r700-gpr-set4 *st* 0 (first fc) (second fc) (third fc) 0)
  (r700-put-cf-alu *st* 0 2 3)
  (r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
  (r700-put-alu-op2 *st* 2 'op2_inst_cube 1 0 0 2 :src1-sel 0 :src1-chan 1 :last 0)
  (r700-put-alu-op2 *st* 3 'op2_inst_cube 1 1 0 2 :src1-sel 0 :src1-chan 0 :last 0)
  (r700-put-alu-op2 *st* 4 'op2_inst_cube 1 2 0 0 :src1-sel 0 :src1-chan 2 :last 0)
  (r700-put-alu-op2 *st* 5 'op2_inst_cube 1 3 0 1 :src1-sel 0 :src1-chan 2 :last 1)
  (r700-run *st* 64)
  (check-eq "CUBE face" (r700-gpr-get *st* 1 3) (fourth fc)))

;; CUBE: vector (1.0, -4.0, 2.0) -> major axis -Y (FaceID 3.0), T = -rz = -2.0, S = rx = 1.0, Z = 2*(-4) = -8.0
;; With OMOD * 2 (1): X=-4.0, Y=2.0, Z=-16.0, W=3.0 (FaceID unaffected by OMOD!)
(r700-reset *st*)
(r700-gpr-set4 *st* 0 (fconst :f32 1.0) (fconst :f32 -4.0) (fconst :f32 2.0) 0)
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
;; src0 = R0.zzxy, src1 = R0.yxzz
(r700-put-alu-op2 *st* 2 'op2_inst_cube 1 0 0 2 :src1-sel 0 :src1-chan 1 :omod 1 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_cube 1 1 0 2 :src1-sel 0 :src1-chan 0 :omod 1 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_cube 1 2 0 0 :src1-sel 0 :src1-chan 2 :omod 1 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_cube 1 3 0 1 :src1-sel 0 :src1-chan 2 :omod 1 :last 1)
(r700-run *st* 64)
(check-eq "CUBE -Y X=T*2 (-4.0)" (r700-gpr-get *st* 1 0) (fconst :f32 -4.0))
(check-eq "CUBE -Y Y=S*2 (2.0)" (r700-gpr-get *st* 1 1) (fconst :f32 2.0))
(check-eq "CUBE -Y Z=2*ma*2 (-16.0)" (r700-gpr-get *st* 1 2) (fconst :f32 -16.0))
(check-eq "CUBE -Y W=FaceID (3.0, no OMOD)" (r700-gpr-get *st* 1 3) (fconst :f32 3.0))

;;; ---- 7. KCache, CFILE, MOVA relative addressing, OOB rules, intra-clause predication ------------

(r700-reset *st*)
(r700-kcache-set *st* 2 19 0 (fconst :f32 77.0)) ; bank 2, cache line 1 (vec 16) + 3 = vec 19
(r700-cfile-set *st* 5 0 (fconst :f32 11.0))
(r700-gpr-set *st* 0 0 (fconst :f32 3.0))        ; will load AR.x = 3 via MOVA
;; Lock KC0: bank 2, LOCK_1 (1), addr 1 -> window [0..15] maps to bank2[16..31]; slot 3 = vec 19
(r700-put-cf-alu *st* 0 2 4 :kcache-bank0 2 :kcache-mode0 1 :kcache-addr0 1)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
;; Group 0: MOVA AR.x = round(R0.x) = 3
(r700-put-alu-op2 *st* 2 'op2_inst_mova 0 0 0 0 :write-mask 0 :last 1)
;; Group 1: R1.x = C[2 + AR.x].x (C[5].x = 11.0), R1.y = KC0[3].x (77.0), R1.z = KC0[16].x (OOB -> 0x7FFFFFFF)
(r700-put-alu-op2 *st* 3 'op2_inst_mov 1 0 (+ +r700-src-cfile-base+ 2) 0 :src0-rel 1 :index-mode 0 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_mov 1 1 (+ +r700-src-kc0-base+ 3) 0 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_mov 1 2 (+ +r700-src-kc0-base+ 16) 0 :last 1)
;; Group 2: intra-clause predication: PRED_SETGT(1.0, 2.0) -> pred=0, then PRED_SEL_ONE skipped, PRED_SEL_ZERO runs
(r700-put-alu-op2 *st* 6 'op2_inst_pred_setgt 0 0 +r700-src-1+ 0 :src1-sel 0 :src1-chan 0
                  :update-pred 1 :write-mask 0 :last 1)
(r700-run *st* 64)
(check-eq "MOVA + CFILE rel = 11.0" (r700-gpr-get *st* 1 0) (fconst :f32 11.0))
(check-eq "KC0 locked read = 77.0" (r700-gpr-get *st* 1 1) (fconst :f32 77.0))
(check-eq "KC0 LOCK_1 OOB = NaN" (r700-gpr-get *st* 1 2) #x7FFFFFFF)
(check-eq "PRED_SETGT(1.0, 3.0) -> pred=0" (r700-pred *st*) 0)

;; Intra-clause PRED_SEL_ZERO / PRED_SEL_ONE
(r700-reset *st*)
(r700-gpr-set *st* 1 0 (fconst :f32 99.0))
(r700-gpr-set *st* 2 0 (fconst :f32 88.0))
(r700-put-cf-alu *st* 0 2 2)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_pred_sete 0 0 +r700-src-0+ 0 :src1-sel +r700-src-1+ :src1-chan 0
                  :update-pred 1 :write-mask 0 :last 1) ; pred = 0
(r700-put-alu-op2 *st* 3 'op2_inst_mov 1 0 +r700-src-1+ 0 :pred-sel 3 :last 0) ; PRED_SEL_ONE -> skipped!
(r700-put-alu-op2 *st* 4 'op2_inst_mov 2 0 +r700-src-1+ 0 :pred-sel 2 :last 1) ; PRED_SEL_ZERO -> executes!
(r700-run *st* 64)
(check-eq "PRED_SEL_ONE skipped (kept 99.0)" (r700-gpr-get *st* 1 0) (fconst :f32 99.0))
(check-eq "PRED_SEL_ZERO executed (1.0)" (r700-gpr-get *st* 2 0) (fconst :f32 1.0))

;; MOVA_GPR_INT + GPR relative read/write + Section 4.6.3 OOB rules + KC1 LOCK_2
(r700-reset *st*)
(setf (r700-gpr-count *st*) 4) ; only R0..R3 valid
(r700-gpr-set *st* 0 0 #xCAFE0000)
(r700-gpr-set *st* 2 0 #xBEEF2222)
(r700-gpr-set *st* 1 0 2) ; AR.x = 2
(r700-gpr-set *st* 3 0 #xAAAA3333)
(r700-kcache-set *st* 3 25 0 #x55551111) ; bank 3, line 0+1 -> slot 25
(r700-put-cf-alu *st* 0 2 4 :kcache-bank1 3 :kcache-mode1 2 :kcache-addr1 0)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_mova_gpr_int 0 0 1 0 :write-mask 0 :last 1) ; AR.x = 2
;; R3.y = R[0 + AR.x].x (= R2.x), R3.z = R[3 + AR.x].x (OOB -> R0.x!), R[3 + AR.x].x = 1 (OOB write inhibited!)
(r700-put-alu-op2 *st* 3 'op2_inst_mov 3 1 0 0 :src0-rel 1 :index-mode 0 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_mov 3 2 3 0 :src0-rel 1 :index-mode 0 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_mov 3 0 +r700-src-1-int+ 0 :dst-rel 1 :index-mode 0 :last 0)
(r700-put-alu-op2 *st* 6 'op2_inst_mov 3 3 (+ +r700-src-kc1-base+ 25) 0 :last 1)
(r700-run *st* 64)
(check-eq "GPR rel read R2.x" (r700-gpr-get *st* 3 1) #xBEEF2222)
(check-eq "GPR rel OOB read -> R0.x" (r700-gpr-get *st* 3 2) #xCAFE0000)
(check-eq "GPR rel OOB write inhibited" (r700-gpr-get *st* 3 0) #xAAAA3333)
(check-eq "KC1 LOCK_2 slot 25" (r700-gpr-get *st* 3 3) #x55551111)

;; Predicate counter stack ops: PRED_SET_CLR, PRED_SET_INV, PRED_SET_POP, PRED_SET_RESTORE, PRED_SETE_PUSH
(check-eq "PRED_SET_CLR -> +MAX" (run-one-alu-op2 'op2_inst_pred_set_clr 0 0) #x7F7FFFFF)
(check-eq "PRED_SET_INV(1.0)->0.0" (run-one-alu-op2 'op2_inst_pred_set_inv (fconst :f32 1.0) 0) 0)
(check-eq "PRED_SET_INV(0.0)->1.0" (run-one-alu-op2 'op2_inst_pred_set_inv 0 0) (fconst :f32 1.0))
(check-eq "PRED_SET_POP(3.0,1.0)->2.0" (run-one-alu-op2 'op2_inst_pred_set_pop (fconst :f32 3.0) (fconst :f32 1.0)) (fconst :f32 2.0))
(check-eq "PRED_SET_POP(1.0,2.0)->0.0" (run-one-alu-op2 'op2_inst_pred_set_pop (fconst :f32 1.0) (fconst :f32 2.0)) 0)
(check-eq "PRED_SET_RESTORE(2.0)->2.0" (run-one-alu-op2 'op2_inst_pred_set_restore (fconst :f32 2.0) 0) (fconst :f32 2.0))
(check-eq "PRED_SETE_PUSH(0,0)->0" (run-one-alu-op2 'op2_inst_pred_sete_push 0 0) 0)
(check-eq "PRED_SETE_PUSH(1,0)->2" (run-one-alu-op2 'op2_inst_pred_sete_push (fconst :f32 1.0) 0) (fconst :f32 2.0))

;;; ---- 8. 64-bit double-precision ALU operations ([R700ISA] Section 4.12 & Chapter 9) ------------

;; 8a. Coissued ADD_64 (slots 0+1 and 2+3, [R700ISA] p. 9-45): 3.0+6.0=9.0, 6.0+12.0=18.0
(r700-reset *st*)
(r700-gpr-set4 *st* 0 #x40080000 #x00000000 #x40180000 #x00000000) ; R0.xy=3.0 (hi,lo), R0.zw=6.0 (hi,lo)
(r700-gpr-set4 *st* 1 #x40280000 #x00000000 0 0)                   ; R1.xy=12.0 (hi,lo)
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_add_64 2 0 0 0 :src1-sel 0 :src1-chan 2 :last 0) ; X = lo(3+6)
(r700-put-alu-op2 *st* 3 'op2_inst_add_64 2 1 0 1 :src1-sel 0 :src1-chan 3 :last 0) ; Y = hi(3+6)
(r700-put-alu-op2 *st* 4 'op2_inst_add_64 2 2 0 2 :src1-sel 1 :src1-chan 0 :last 0) ; Z = lo(6+12)
(r700-put-alu-op2 *st* 5 'op2_inst_add_64 2 3 0 3 :src1-sel 1 :src1-chan 1 :last 1) ; W = hi(6+12)
(check-eq "ADD_64 coissue ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "ADD_64 3+6 lo=0" (r700-gpr-get *st* 2 0) #x00000000)
(check-eq "ADD_64 3+6 hi=9.0" (r700-gpr-get *st* 2 1) #x40220000)
(check-eq "ADD_64 6+12 lo=0" (r700-gpr-get *st* 2 2) #x00000000)
(check-eq "ADD_64 6+12 hi=18.0" (r700-gpr-get *st* 2 3) #x40320000)

;; ADD_64 with src1_neg, omod*2, and +inf + -inf = NaN64
(r700-reset *st*)
(r700-gpr-set4 *st* 0 #x40180000 #x00000000 #x40080000 #x00000000) ; 6.0, 3.0
(r700-gpr-set4 *st* 1 #x7FF00000 #x00000000 #xFFF00000 #x00000000) ; +inf, -inf
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_add_64 2 0 0 0 :src1-sel 0 :src1-chan 2 :src1-neg 1 :omod 1 :last 0) ; (6-3)*2 = 6.0
(r700-put-alu-op2 *st* 3 'op2_inst_add_64 2 1 0 1 :src1-sel 0 :src1-chan 3 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_add_64 2 2 1 0 :src1-sel 1 :src1-chan 2 :last 0) ; +inf + -inf = NaN64
(r700-put-alu-op2 *st* 5 'op2_inst_add_64 2 3 1 1 :src1-sel 1 :src1-chan 3 :last 1)
(check-eq "ADD_64 mod/NaN ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "ADD_64 (6-3)*2 hi=6.0" (r700-gpr-get *st* 2 1) #x40180000)
(check-eq "ADD_64 inf-inf lo=0" (r700-gpr-get *st* 2 2) #x00000000)
(check-eq "ADD_64 inf-inf hi=NaN64" (r700-gpr-get *st* 2 3) #xFFF80000)

;; 8b. 4-slot MUL_64 ([R700ISA] p. 9-98): 3.0 * 6.0 = 18.0 replicated to (X,Y) and (Z,W) + coissued Trans SQRT
(r700-reset *st*)
(r700-gpr-set4 *st* 0 #x40080000 #x00000000 #x40180000 #x00000000) ; 3.0, 6.0
(r700-gpr-set *st* 1 0 (fconst :f32 25.0))
(r700-put-cf-alu *st* 0 2 4)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_mul_64 2 0 0 0 :src1-sel 0 :src1-chan 2 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_mul_64 2 1 0 0 :src1-sel 0 :src1-chan 2 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_mul_64 2 2 0 0 :src1-sel 0 :src1-chan 2 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_mul_64 2 3 0 1 :src1-sel 0 :src1-chan 3 :last 0)
(r700-put-alu-op2 *st* 6 'op2_inst_sqrt_ieee 3 0 1 0 :last 1) ; Trans slot coissue!
(check-eq "MUL_64+Trans ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "MUL_64 3*6 X=lo" (r700-gpr-get *st* 2 0) #x00000000)
(check-eq "MUL_64 3*6 Y=hi(18.0)" (r700-gpr-get *st* 2 1) #x40320000)
(check-eq "MUL_64 3*6 Z=lo" (r700-gpr-get *st* 2 2) #x00000000)
(check-eq "MUL_64 3*6 W=hi(18.0)" (r700-gpr-get *st* 2 3) #x40320000)
(check-eq "MUL_64 coissue Trans SQRT(25)=5" (r700-gpr-get *st* 3 0) (fconst :f32 5.0))

;; 8c. 4-slot MULADD_64, _M2, _M4, _D2 ([R700ISA] p. 9-107): 3.0*6.0+12.0 = 30.0, 60.0, 120.0, 15.0
(dolist (tc (list (list 'op3_inst_muladd_64    #x403E0000)  ; 30.0
                  (list 'op3_inst_muladd_64_m2 #x404E0000)  ; 60.0
                  (list 'op3_inst_muladd_64_m4 #x405E0000)  ; 120.0
                  (list 'op3_inst_muladd_64_d2 #x402E0000))) ; 15.0
  (let ((code (r700-resolve-enum 'alu_word1_op3 'alu_inst (first tc))))
    (r700-reset *st*)
    (r700-gpr-set4 *st* 0 #x40080000 #x00000000 #x40180000 #x00000000) ; 3.0, 6.0
    (r700-gpr-set4 *st* 1 #x40280000 #x00000000 0 0)                   ; 12.0
    (r700-put-cf-alu *st* 0 2 3)
    (r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
    (r700-put-alu-op3 *st* 2 code 2 0 0 0 0 2 1 0 :last 0)
    (r700-put-alu-op3 *st* 3 code 2 1 0 0 0 2 1 0 :last 0)
    (r700-put-alu-op3 *st* 4 code 2 2 0 0 0 2 1 0 :last 0)
    (r700-put-alu-op3 *st* 5 code 2 3 0 1 0 3 1 1 :last 1)
    (check-eq "MULADD_64* ended" (r700-run *st* 64) +r700-status-ended+)
    (check-eq "MULADD_64* lo=0" (r700-gpr-get *st* 2 0) 0)
    (check-eq "MULADD_64* hi" (r700-gpr-get *st* 2 1) (second tc))
    (check-eq "MULADD_64* W=hi" (r700-gpr-get *st* 2 3) (second tc))))

;; 8d. FLT32_TO_FLT64 & FLT64_TO_FLT32 ([R700ISA] p. 9-64, 9-66)
(r700-reset *st*)
(r700-gpr-set4 *st* 0 (fconst :f32 0.5) (fconst :f32 1.0) #xFFC00000 0)
(r700-put-cf-alu *st* 0 2 7)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
;; Group 0: FLT32_TO_FLT64(0.5f -> R1.xy, -qNaN -> R1.zw)
(r700-put-alu-op2 *st* 2 'op2_inst_flt32_to_flt64 1 0 0 0 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_flt32_to_flt64 1 1 0 0 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_flt32_to_flt64 1 2 0 2 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_flt32_to_flt64 1 3 0 0 :last 1)
;; Group 1: FLT64_TO_FLT32(R1.yx=0.5 -> R2.x, R1.wz=-qNaN -> R2.z)
(r700-put-alu-op2 *st* 6 'op2_inst_flt64_to_flt32 2 0 1 1 :last 0) ; even = MSW (R1.y)
(r700-put-alu-op2 *st* 7 'op2_inst_flt64_to_flt32 2 1 1 0 :last 0) ; odd  = LSW (R1.x)
(r700-put-alu-op2 *st* 8 'op2_inst_flt64_to_flt32 2 2 1 3 :last 0) ; even = MSW (R1.w)
(r700-put-alu-op2 *st* 9 'op2_inst_flt64_to_flt32 2 3 1 2 :last 1) ; odd  = LSW (R1.z)
(check-eq "FLT32<->FLT64 ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "FLT32_TO_FLT64(0.5) lo" (r700-gpr-get *st* 1 0) #x00000000)
(check-eq "FLT32_TO_FLT64(0.5) hi" (r700-gpr-get *st* 1 1) #x3FE00000)
(check-eq "FLT32_TO_FLT64(-qNaN) hi=NaN64" (r700-gpr-get *st* 1 3) #xFFF80000)
(check-eq "FLT64_TO_FLT32(0.5)=0.5f" (r700-gpr-get *st* 2 0) (fconst :f32 0.5))
(check-eq "FLT64_TO_FLT32 odd=0" (r700-gpr-get *st* 2 1) 0)
(check-eq "FLT64_TO_FLT32(-qNaN)=0xFFC00000" (r700-gpr-get *st* 2 2) #xFFC00000)

;; 8e. FRACT_64 ([R700ISA] p. 9-69 exact worked examples)
(r700-reset *st*)
(r700-gpr-set4 *st* 0 #x4021A0F4 #xF077BCA7 #x402A39F1 #xA0AC1721)
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_fract_64 1 0 0 0 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_fract_64 1 1 0 1 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_fract_64 1 2 0 2 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_fract_64 1 3 0 3 :last 1)
(check-eq "FRACT_64 ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "FRACT_64(8.814369) lo" (r700-gpr-get *st* 1 0) #x077BCA70)
(check-eq "FRACT_64(8.814369) hi" (r700-gpr-get *st* 1 1) #x3FEA0F4F)
(check-eq "FRACT_64(13.113172) lo" (r700-gpr-get *st* 1 2) #x560B9080)
(check-eq "FRACT_64(13.113172) hi" (r700-gpr-get *st* 1 3) #x3FBCF8D0)

;; 8f. FREXP_64 ([R700ISA] p. 9-71 exact worked example: 3.0 -> X=0, Y=2, Z=0, W=0x3FE80000)
(r700-reset *st*)
(r700-gpr-set4 *st* 0 #x40080000 #x00000000 0 0)
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_frexp_64 1 0 0 0 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_frexp_64 1 1 0 1 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_frexp_64 1 2 0 0 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_frexp_64 1 3 0 0 :last 1)
(check-eq "FREXP_64 ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "FREXP_64(3.0) X=0" (r700-gpr-get *st* 1 0) 0)
(check-eq "FREXP_64(3.0) Y=exp(2)" (r700-gpr-get *st* 1 1) 2)
(check-eq "FREXP_64(3.0) Z=frac.lo(0)" (r700-gpr-get *st* 1 2) 0)
(check-eq "FREXP_64(3.0) W=frac.hi(0.75)" (r700-gpr-get *st* 1 3) #x3FE80000)

;; 8g. LDEXP_64 ([R700ISA] p. 9-78 exact worked examples)
(r700-reset *st*)
(r700-gpr-set4 *st* 0 #x47F00000 #x6FC6A731 #xC7EFFFFE #xE072B19F)
(r700-gpr-set4 *st* 1 #x2C6 #x15E 0 0)
(r700-put-cf-alu *st* 0 2 3)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_ldexp_64 2 0 0 0 :src1-sel 1 :src1-chan 0 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_ldexp_64 2 1 0 1 :src1-sel 1 :src1-chan 0 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_ldexp_64 2 2 0 2 :src1-sel 1 :src1-chan 1 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_ldexp_64 2 3 0 3 :src1-sel 1 :src1-chan 1 :last 1)
(check-eq "LDEXP_64 ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "LDEXP_64 ex1 lo" (r700-gpr-get *st* 2 0) #x6FC6A731)
(check-eq "LDEXP_64 ex1 hi" (r700-gpr-get *st* 2 1) #x74500000)
(check-eq "LDEXP_64 ex2 lo" (r700-gpr-get *st* 2 2) #xE072B19F)
(check-eq "LDEXP_64 ex2 hi" (r700-gpr-get *st* 2 3) #xDDCFFFFE)

;; 8h. PRED_SETE_64, PRED_SETGT_64, PRED_SETGE_64 ([R700ISA] p. 9-128..9-140)
(r700-reset *st*)
(r700-gpr-set4 *st* 0 #x40180000 #x00000000 #x40080000 #x00000000) ; 6.0, 3.0
(r700-gpr-set *st* 4 0 99) ; sentinel for predicated instruction
(r700-put-cf-alu *st* 0 2 6)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
;; Group 0: PRED_SETE_64(6.0, 6.0 -> true: 0, pred=1) and PRED_SETGE_64(3.0, 6.0 -> false: -1)
(r700-put-alu-op2 *st* 2 'op2_inst_pred_sete_64 1 0 0 0 :src1-sel 0 :src1-chan 0 :last 0)
(r700-put-alu-op2 *st* 3 'op2_inst_pred_sete_64 1 1 0 1 :src1-sel 0 :src1-chan 1 :last 0)
(r700-put-alu-op2 *st* 4 'op2_inst_pred_setge_64 1 2 0 2 :src1-sel 0 :src1-chan 0 :last 0)
(r700-put-alu-op2 *st* 5 'op2_inst_pred_setge_64 1 3 0 3 :src1-sel 0 :src1-chan 1 :last 1)
;; Group 1: PRED_SETGT_64(6.0, 3.0 -> true: 0, update_pred=1)
(r700-put-alu-op2 *st* 6 'op2_inst_pred_setgt_64 2 0 0 0 :src1-sel 0 :src1-chan 2 :update-pred 1 :last 0)
(r700-put-alu-op2 *st* 7 'op2_inst_pred_setgt_64 2 1 0 1 :src1-sel 0 :src1-chan 3 :last 1)
;; Group 2: PRED_SEL_ONE MOV R4.x = 1_int (executes because pred=1!)
(r700-put-alu-op2 *st* 8 'op2_inst_mov 4 0 +r700-src-1-int+ 0 :pred-sel 3 :last 1)
(check-eq "PRED_SET*_64 ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "PRED_SETE_64(6,6) X=0" (r700-gpr-get *st* 1 0) 0)
(check-eq "PRED_SETE_64(6,6) Y=0" (r700-gpr-get *st* 1 1) 0)
(check-eq "PRED_SETGE_64(3,6) Z=-1" (r700-gpr-get *st* 1 2) #xFFFFFFFF)
(check-eq "PRED_SETGE_64(3,6) W=-1" (r700-gpr-get *st* 1 3) #xFFFFFFFF)
(check-eq "PRED_SETGT_64(6,3) X=0" (r700-gpr-get *st* 2 0) 0)
(check-eq "PRED_SETGT_64(6,3) pred=1" (r700-pred *st*) 1)
(check-eq "PRED_SETGT_64 gated MOV ran" (r700-gpr-get *st* 4 0) 1)

;;; ---- 9. Explicit refusal on undescribed or malformed multi-slot opcodes ------------------------

(r700-reset *st*)
(r700-put-cf-alu *st* 0 2 0)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 2 'op2_inst_add_64 0 0 0 0 :src1-sel 0 :src1-chan 0 :last 1) ; malformed 1-slot ADD_64
(check-eq "malformed 1-slot ADD_64 refused" (r700-run *st* 64) +r700-status-refused+)
(check "malformed ADD_64 bad-op recorded" (>= (r700-bad-op *st*) 0))

(r700-reset *st*)
(r700-put-cf-alu *st* 0 2 0)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op3 *st* 2 31 0 0 0 0 0 0 0 0 :last 1) ; undescribed OP3 opcode 31
(check-eq "undescribed OP3 31 refused" (r700-run *st* 64) +r700-status-refused+)

(format t "r700_sem: ~D checks, ~D failed~%" *checks* *fails*)
(unless (= *fails* 0) (error "r700_sem failed"))
