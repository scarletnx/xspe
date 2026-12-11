;;;; sem.lisp - RDNA semantics: the registry gen/sem-<table>.lisp fills, the lane forms, the hand-written remainder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (defrdnasem v_add_nc_u32 32 (rdna-d (wrap 32 (+ (rdna-s 0) (rdna-s 1)))))
;;;;
;;;; One lane's semantics of an opcode (all its encodings: v_add_nc_u32 is VOP2
;;;; and VOP3), in the core vocabulary (docs/norm.md; the IEEE primitives of
;;;; docs/float.md on u32 bit patterns) and these forms of a lane's state, as
;;;; GCN's (src/isa/gcn/sem.lisp):
;;;;
;;;;   (rdna-s i)       source i (S0 S1 S2), 32 bits
;;;;   (rdna-d)         the destination as it was (s_cmovk's D)
;;;;   (rdna-scc)       SCC, 0 or 1 (with no argument: not the state's accessor (rdna-scc wave))
;;;;   (rdna-vcc)       this lane's bit of VCC (VOP3's v_cndmask: of S2)
;;;;   (rdna-simm16)    SOPK's immediate
;;;;   (rdna-k)         the literal of V_MADAK/V_MADMK (VOP2's 32 bits after the instruction)
;;;;   (rdna-exec)      EXEC; (rdna-set-exec x) its write (the saveexec opcodes)
;;;;   (rdna-d x) (rdna-set-scc x) (rdna-set-vcc x)   the writes
;;;;
;;;; A scalar opcode of 64-bit operands (_b64, _u64, _i64; width 64) reads each
;;;; source as one 64-bit value and writes a 64-bit D: its integer results
;;;; wrap at 64 bits (gcngen's wide reading).
;;;;
;;;; Every read is of the values before the instruction. For a compare (VOPC,
;;;; VOP3's compares) D is the lane's bit of the destination mask: VCC, or
;;;; VOP3's SDST.
;;;;
;;;; gen/sem-rdna1.lisp and gen/sem-rdna2.lisp are generated (tools/gcngen
;;;; --family gfx10 --sem, from chapter 12's pseudo-code of the RDNA 1 guide
;;;; [RDNA1ISA] and the RDNA 2 guide [RDNA2ISA]); what it could not read is in
;;;; gen/unread-<table>.lisp as (:sem name why). The hand-written
;;;; remainder is below, each with its source. tests/isa/rdna/semgpu.lisp runs
;;;; every 32-bit integer VALU semantics here on the GPU (rdna_sem_gpu).

(in-package :isa.rdna)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (rdna-sem (:conc-name rdnas-)) name width body (hand nil))
  (defvar *rdna-sems* (make-hash-table :test 'equal))
  (defun find-rdna-sem (name)
    "the semantics of the opcode NAME (a symbol or string), or nil"
    (gethash (string-downcase (string name)) *rdna-sems*))
  (defun register-rdna-sem (name width body hand)
    (setf (gethash (string-downcase (string name)) *rdna-sems*)
          (make-rdna-sem :name name :width width :body body :hand hand))
    name)
  (defun rdna-sem-list ()
    (let ((l nil)) (maphash (lambda (k v) (declare (ignore k)) (push v l)) *rdna-sems*)
      (sort l #'string< :key (lambda (s) (string (rdnas-name s)))))))

(defmacro defrdnasem (name width &body body)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-rdna-sem ',name ,width ',body nil)))

(defmacro defrdnasem-hand (name width source &body body)
  "a hand-written semantics, SOURCE saying why and from where"
  (declare (ignore source))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-rdna-sem ',name ,width ',body t)))

;;; ---- the hand-written remainder ----------------------------------------------------------------

;; GCN's G-14 again: RDNA 2's V_BFE_I32, (S0.i >> S1.u[4:0]) & ((1 << S2.u[4:0]) - 1) [RDNA2ISA] 12.12,
;; does not sign-extend the field; the hardware does (LLVM's AMDGPU BFE_I32 [LLVM-AMDGPU]). A field that
;; runs past bit 31 (offset + width > 32) is bits 31..offset, sign-extended from bit 31: the device's
;; answer (rdna_sem_gpu: S0 80000001h, offset 24, width 22 gives FFFFFF80h). Width 0 gives 0.
(defrdnasem-hand v_bfe_i32 32 "G-14, as GCN's; past bit 31 by the device"
  (rdna-d (let ((w (ldb (byte 5 0) (rdna-s 2))) (o (ldb (byte 5 0) (rdna-s 1))))
            (if (= w 0)
                0
                (if (> (+ o w) 32)
                    (wrap 32 (ash (sext 32 (rdna-s 0)) (- o)))
                    (wrap 32 (ash (sext 32 (wrap 32 (ash (rdna-s 0) (- 32 (+ o w))))) (- w 32))))))))

;; RDNA 2 32-bit float VALU operations unread by gcngen's pseudo-code reader [RDNA2ISA] 12.8:
;;   V_FLOOR_F32: round toward -infinity (floor).
;;   V_SIN_F32 / V_COS_F32: D.f = sin/cos(S0.f * 2 * PI) (input in turns, not radians).
(defrdnasem-hand v_floor_f32 32 "[RDNA2ISA] 12.8 V_FLOOR_F32: round toward -infinity"
  (rdna-d (fround-int :f32 :rdn (rdna-s 0))))
(defrdnasem-hand v_sin_f32 32 "[RDNA2ISA] 12.8 V_SIN_F32: sin(S0.f * 2 * PI)"
  (rdna-d (fsin :f32 (fmul :f32 :rne (rdna-s 0) (fconst :f32 6.2831855)))))
(defrdnasem-hand v_cos_f32 32 "[RDNA2ISA] 12.8 V_COS_F32: cos(S0.f * 2 * PI)"
  (rdna-d (fcos :f32 (fmul :f32 :rne (rdna-s 0) (fconst :f32 6.2831855)))))

;; What the RDNA 1 guide [RDNA1ISA] (the PS5's table, gen/sem-rdna1.lisp) prints in a form gcngen does not read,
;; each from its section of chapter 12 (the RDNA 2 guide [RDNA2ISA] prints the same rows):
;;   V_MED3_F32 (12.12, VOP3 343): if any source is NaN, V_MIN3_F32 of them; else, where V_MAX3_F32 of the
;;     three is S0, V_MAX_F32(S1, S2), where it is S1, V_MAX_F32(S0, S2), else V_MAX_F32(S0, S1).
(defrdnasem-hand v_med3_f32 32 "[RDNA1ISA] 12.12 V_MED3_F32: an if/else chain, no 'D = ' form"
  (rdna-d (if (/= (logior (funord :f32 (rdna-s 0) (rdna-s 0)) (funord :f32 (rdna-s 1) (rdna-s 1))
                          (funord :f32 (rdna-s 2) (rdna-s 2)))
                  0)
              (fminnum :f32 (fminnum :f32 (rdna-s 0) (rdna-s 1)) (rdna-s 2))
              (if (/= (feq :f32 (fmaxnum :f32 (fmaxnum :f32 (rdna-s 0) (rdna-s 1)) (rdna-s 2)) (rdna-s 0)) 0)
                  (fmaxnum :f32 (rdna-s 1) (rdna-s 2))
                  (if (/= (feq :f32 (fmaxnum :f32 (fmaxnum :f32 (rdna-s 0) (rdna-s 1)) (rdna-s 2)) (rdna-s 1)) 0)
                      (fmaxnum :f32 (rdna-s 0) (rdna-s 2))
                      (fmaxnum :f32 (rdna-s 0) (rdna-s 1)))))))
;;   V_RNDNE_F32 (12.8, VOP1 35): "round-to-nearest-even semantics" (floor(S0 + 0.5), less 1 where
;;     floor(S0) is even and the fraction is one half: ties to even).
(defrdnasem-hand v_rndne_f32 32 "[RDNA1ISA] 12.8 V_RNDNE_F32: a statement after the result"
  (rdna-d (fround-int :f32 :rne (rdna-s 0))))
;;   V_CVT_PKRTZ_F16_F32 (12.7, VOP2 47): D.f16_lo = f32_to_f16(S0.f32), D.f16_hi = f32_to_f16(S1.f32),
;;     rounding toward zero.
(defrdnasem-hand v_cvt_pkrtz_f16_f32 32 "[RDNA1ISA] 12.7 V_CVT_PKRTZ_F16_F32: two halves, no 'D = ' form"
  (rdna-d (logior (ash (ldb (byte 16 0) (fcvt :f16 :f32 :rtz (rdna-s 1))) 16)
                  (ldb (byte 16 0) (fcvt :f16 :f32 :rtz (rdna-s 0))))))
;;   S_WQM_B64 (12.3, SOP1 10): D[i] = (S0[(i & ~3):(i | 3)] != 0), each quad of lanes all set when any
;;     lane of it is; SCC = (D != 0). (GCN's hand form, src/isa/gcn/sem.lisp, on the 64-bit value.)
(defrdnasem-hand s_wqm_b64 64 "[RDNA1ISA] 12.3 S_WQM_B64: a loop over the bits"
  (rdna-d (let ((q (logand (logior (rdna-s 0) (ash (rdna-s 0) (- 1)) (ash (rdna-s 0) (- 2)) (ash (rdna-s 0) (- 3)))
                           #x1111111111111111)))
            (logior q (ash q 1) (ash q 2) (ash q 3))))
  (rdna-set-scc (b2i (/= (logand (logior (rdna-s 0) (ash (rdna-s 0) (- 1)) (ash (rdna-s 0) (- 2)) (ash (rdna-s 0) (- 3)))
                                 #x1111111111111111)
                         0))))
;;   S_LSHL1_ADD_U32 .. S_LSHL4_ADD_U32 (12.1, SOP2 46-49): D.u = (S0.u << N) + S1.u, N the opcode's 1..4;
;;     SCC = ((S0.u << N) + S1.u >= 0x100000000): the sum's carry out of 32 bits, S0's bits shifted out
;;     counted.
(defmacro def-rdna-lshl-add (name n)
  `(defrdnasem-hand ,name 32 ,(format nil "[RDNA1ISA] 12.1 ~:@(~A~): the name N (~D)" name n)
     (rdna-d (wrap 32 (+ (wrap 32 (ash (rdna-s 0) ,n)) (rdna-s 1))))
     (rdna-set-scc (b2i (>= (+ (ash (rdna-s 0) ,n) (rdna-s 1)) #x100000000)))))
(def-rdna-lshl-add s_lshl1_add_u32 1)
(def-rdna-lshl-add s_lshl2_add_u32 2)
(def-rdna-lshl-add s_lshl3_add_u32 3)
(def-rdna-lshl-add s_lshl4_add_u32 4)

;;; ---- expanded ALU semantics (SOP2/SOPK/SOP1/VOP2/VOP1/VOPC/VOP3A/VOP3B/VOP3P/VOPD) ------------
;;; Each form follows [RDNA1ISA]/[RDNA2ISA] chapter 12 or [AMDMRISA] (RDNA 3/4) in the core vocabulary.

;; helper macros for repeated spec patterns (used inside DEFRDNASEM-HAND bodies)
(defmacro rdna-ieee-class (fmt x mask)
  "IEEE 754 float classification bitmask ([RDNA2ISA] 12.9 V_CMP_CLASS_F*):
   bit 0 sNaN, 1 qNaN, 2 -Inf, 3 -Normal, 4 -Subnormal, 5 -0, 6 +0, 7 +Subnormal, 8 +Normal, 9 +Inf"
  (let ((vx (gensym "X")) (vm (gensym "M")) (neg (gensym "N")))
    `(let* ((,vx ,x) (,vm ,mask) (,neg (/= (fsign ,fmt ,vx) 0)))
       (b2i (/= (logand ,vm
                        (cond ((fsnan-p ,fmt ,vx) #x001)
                              ((fnan-p ,fmt ,vx) #x002)
                              ((finf-p ,fmt ,vx) (if ,neg #x004 #x200))
                              ((fzero-p ,fmt ,vx) (if ,neg #x020 #x040))
                              ((fsubnormal-p ,fmt ,vx) (if ,neg #x010 #x080))
                              (t (if ,neg #x008 #x100))))
                0)))))

(defmacro rdna-frexp-exp (fmt x bias w)
  "exponent e of frexp(x) = m * 2^e with m in [0.5, 1) ([RDNA2ISA] 12.8 V_FREXP_EXP_*): 0 for 0/Inf/NaN"
  (let ((vx (gensym "X")) (sig (gensym "S")))
    `(let ((,vx ,x))
       (if (or (fzero-p ,fmt ,vx) (finf-p ,fmt ,vx) (fnan-p ,fmt ,vx))
           0
           (let ((,sig (fsig ,fmt ,vx)))
             (wrap ,w (+ (funit-exp ,fmt ,vx) (integer-length ,sig) ,(- bias))))))))

(defmacro rdna-frexp-mant (fmt x sigbits bias)
  "mantissa m of frexp(x) in (-1,-0.5] U [0.5,1) ([RDNA2ISA] 12.8 V_FREXP_MANT_*): x itself for 0/Inf/NaN"
  (let ((vx (gensym "X")) (sig (gensym "S")))
    `(let ((,vx ,x))
       (if (or (fzero-p ,fmt ,vx) (finf-p ,fmt ,vx) (fnan-p ,fmt ,vx))
           ,vx
           (let ((,sig (fsig ,fmt ,vx)))
             (fround-parts ,fmt :rne (fsign ,fmt ,vx) (- ,(- bias) (integer-length ,sig)) ,sig))))))

(defmacro rdna-bf16-to-f32 (x)
  "bfloat16 in low 16 bits -> binary32 bit pattern (exact)"
  `(ash (ldb (byte 16 0) ,x) 16))

(defmacro rdna-mul-dx9 (a b)
  "DX9 legacy f32 multiply ([RDNA2ISA] 12.7 V_MUL_LEGACY_F32, RDNA 3/4 V_MUL_DX9_ZERO_F32): 0 * anything = +0.0"
  (let ((va (gensym "A")) (vb (gensym "B")))
    `(let ((,va ,a) (,vb ,b))
       (if (or (fzero-p :f32 ,va) (fzero-p :f32 ,vb)) 0 (fmul :f32 :rne ,va ,vb)))))

(defmacro rdna-div-fixup (fmt q d n)
  "IEEE division fixup ([RDNA2ISA] 12.12 V_DIV_FIXUP_F*): Q=S0, D=S1 (denom), N=S2 (numer)"
  (let ((vq (gensym "Q")) (vd (gensym "D")) (vn (gensym "N")) (sgn (gensym "S")))
    `(let* ((,vq ,q) (,vd ,d) (,vn ,n)
            (,sgn (logxor (fsign ,fmt ,vn) (fsign ,fmt ,vd))))
       (cond ((or (fnan-p ,fmt ,vn) (fnan-p ,fmt ,vd)) (fdefault-nan ,fmt))
             ((and (finf-p ,fmt ,vn) (finf-p ,fmt ,vd)) (fdefault-nan ,fmt))
             ((and (fzero-p ,fmt ,vn) (fzero-p ,fmt ,vd)) (fdefault-nan ,fmt))
             ((or (finf-p ,fmt ,vn) (fzero-p ,fmt ,vd)) (finfinity ,fmt ,sgn))
             ((or (fzero-p ,fmt ,vn) (finf-p ,fmt ,vd))
              (if (= ,sgn 0) 0 ,(ecase fmt (:f16 #x8000) (:f32 #x80000000) (:f64 #x8000000000000000))))
             (t (if (= ,sgn 0) (fabs ,fmt ,vq) (fneg ,fmt (fabs ,fmt ,vq))))))))

;; ---- SOP2 hand semantics ----
(defrdnasem-hand s_absdiff_i32 32 "[RDNA2ISA] 12.1 S_ABSDIFF_I32: |wrap32(S0 - S1)|, SCC = (D != 0)"
  (rdna-d (let ((d (wrap 32 (- (rdna-s 0) (rdna-s 1)))))
            (if (< (sext 32 d) 0) (wrap 32 (- d)) d)))
  (rdna-set-scc (b2i (/= (wrap 32 (- (rdna-s 0) (rdna-s 1))) 0))))

(defrdnasem-hand s_bfe_i32 32 "[RDNA2ISA] 12.1 S_BFE_I32 + G-14: signed bitfield extract, SCC = (D != 0)"
  (rdna-d (let ((o (ldb (byte 5 0) (rdna-s 1))) (w (ldb (byte 7 16) (rdna-s 1))))
            (cond ((= w 0) 0)
                  ((>= (+ o w) 32) (wrap 32 (ash (sext 32 (rdna-s 0)) (- o))))
                  (t (wrap 32 (ash (sext 32 (wrap 32 (ash (rdna-s 0) (- 32 (+ o w))))) (- w 32)))))))
  (rdna-set-scc (b2i (/= (let ((o (ldb (byte 5 0) (rdna-s 1))) (w (ldb (byte 7 16) (rdna-s 1))))
                           (cond ((= w 0) 0)
                                 ((>= (+ o w) 32) (wrap 32 (ash (sext 32 (rdna-s 0)) (- o))))
                                 (t (wrap 32 (ash (sext 32 (wrap 32 (ash (rdna-s 0) (- 32 (+ o w))))) (- w 32))))))
                         0))))

(defrdnasem-hand s_bfe_i64 64 "[RDNA2ISA] 12.1 S_BFE_I64 + G-14: 64-bit signed bitfield extract, SCC = (D != 0)"
  (rdna-d (let ((o (ldb (byte 6 0) (rdna-s 1))) (w (ldb (byte 7 16) (rdna-s 1))))
            (cond ((= w 0) 0)
                  ((>= (+ o w) 64) (wrap 64 (ash (sext 64 (rdna-s 0)) (- o))))
                  (t (wrap 64 (ash (sext 64 (wrap 64 (ash (rdna-s 0) (- 64 (+ o w))))) (- w 64)))))))
  (rdna-set-scc (b2i (/= (let ((o (ldb (byte 6 0) (rdna-s 1))) (w (ldb (byte 7 16) (rdna-s 1))))
                           (cond ((= w 0) 0)
                                 ((>= (+ o w) 64) (wrap 64 (ash (sext 64 (rdna-s 0)) (- o))))
                                 (t (wrap 64 (ash (sext 64 (wrap 64 (ash (rdna-s 0) (- 64 (+ o w))))) (- w 64))))))
                         0))))

(defrdnasem-hand s_pack_hl_b32_b16 32 "[AMDMRISA] RDNA 3/4 S_PACK_HL_B32_B16: {S1[15:0], S0[31:16]}"
  (rdna-d (logior (ash (ldb (byte 16 0) (rdna-s 1)) 16) (ldb (byte 16 16) (rdna-s 0)))))

(defrdnasem-hand s_and_not1_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ANDN2_B32"
  (rdna-d (logand (rdna-s 0) (wrap 32 (lognot (rdna-s 1)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 32 (lognot (rdna-s 1)))) 0))))

(defrdnasem-hand s_and_not1_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ANDN2_B64"
  (rdna-d (logand (rdna-s 0) (wrap 64 (lognot (rdna-s 1)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 64 (lognot (rdna-s 1)))) 0))))

(defrdnasem-hand s_or_not1_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ORN2_B32"
  (rdna-d (logior (rdna-s 0) (wrap 32 (lognot (rdna-s 1)))))
  (rdna-set-scc (b2i (/= (logior (rdna-s 0) (wrap 32 (lognot (rdna-s 1)))) 0))))

(defrdnasem-hand s_or_not1_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ORN2_B64"
  (rdna-d (logior (rdna-s 0) (wrap 64 (lognot (rdna-s 1)))))
  (rdna-set-scc (b2i (/= (logior (rdna-s 0) (wrap 64 (lognot (rdna-s 1)))) 0))))

;; ---- SOPK hand semantics ----
(defrdnasem-hand s_addk_i32 32 "[RDNA2ISA] 12.2 S_ADDK_I32: D += sext16(SIMM16), SCC = signed overflow"
  (rdna-d (wrap 32 (+ (rdna-d) (wrap 32 (sext 16 (rdna-simm16))))))
  (rdna-set-scc (add-overflow 32 (rdna-d) (wrap 32 (sext 16 (rdna-simm16))))))

;; ---- SOP1 hand semantics ----
(defrdnasem-hand s_wqm_b32 32 "[RDNA2ISA] 12.3 S_WQM_B32: whole quad mode on 32-bit mask"
  (rdna-d (let ((q (logand (logior (rdna-s 0) (ash (rdna-s 0) -1) (ash (rdna-s 0) -2) (ash (rdna-s 0) -3))
                           #x11111111)))
            (logior q (ash q 1) (ash q 2) (ash q 3))))
  (rdna-set-scc (b2i (/= (rdna-s 0) 0))))

(defrdnasem-hand s_quadmask_b32 32 "[RDNA2ISA] 12.3 S_QUADMASK_B32: bit i = (S0[4i+3:4i] != 0)"
  (rdna-d (let ((s (rdna-s 0)))
            (logior (b2i (/= (ldb (byte 4 0) s) 0))
                    (ash (b2i (/= (ldb (byte 4 4) s) 0)) 1)
                    (ash (b2i (/= (ldb (byte 4 8) s) 0)) 2)
                    (ash (b2i (/= (ldb (byte 4 12) s) 0)) 3)
                    (ash (b2i (/= (ldb (byte 4 16) s) 0)) 4)
                    (ash (b2i (/= (ldb (byte 4 20) s) 0)) 5)
                    (ash (b2i (/= (ldb (byte 4 24) s) 0)) 6)
                    (ash (b2i (/= (ldb (byte 4 28) s) 0)) 7))))
  (rdna-set-scc (b2i (/= (rdna-s 0) 0))))

(defrdnasem-hand s_quadmask_b64 64 "[RDNA2ISA] 12.3 S_QUADMASK_B64: bit i = (S0[4i+3:4i] != 0)"
  (rdna-d (let ((s (rdna-s 0)))
            (logior (b2i (/= (ldb (byte 4 0) s) 0))
                    (ash (b2i (/= (ldb (byte 4 4) s) 0)) 1)
                    (ash (b2i (/= (ldb (byte 4 8) s) 0)) 2)
                    (ash (b2i (/= (ldb (byte 4 12) s) 0)) 3)
                    (ash (b2i (/= (ldb (byte 4 16) s) 0)) 4)
                    (ash (b2i (/= (ldb (byte 4 20) s) 0)) 5)
                    (ash (b2i (/= (ldb (byte 4 24) s) 0)) 6)
                    (ash (b2i (/= (ldb (byte 4 28) s) 0)) 7)
                    (ash (b2i (/= (ldb (byte 4 32) s) 0)) 8)
                    (ash (b2i (/= (ldb (byte 4 36) s) 0)) 9)
                    (ash (b2i (/= (ldb (byte 4 40) s) 0)) 10)
                    (ash (b2i (/= (ldb (byte 4 44) s) 0)) 11)
                    (ash (b2i (/= (ldb (byte 4 48) s) 0)) 12)
                    (ash (b2i (/= (ldb (byte 4 52) s) 0)) 13)
                    (ash (b2i (/= (ldb (byte 4 56) s) 0)) 14)
                    (ash (b2i (/= (ldb (byte 4 60) s) 0)) 15))))
  (rdna-set-scc (b2i (/= (rdna-s 0) 0))))

(defrdnasem-hand s_brev_b32 32 "[RDNA2ISA] 12.3 S_BREV_B32: reverse 32 bits"
  (rdna-d (bitrev 32 (rdna-s 0))))

(defrdnasem-hand s_brev_b64 64 "[RDNA2ISA] 12.3 S_BREV_B64: reverse 64 bits"
  (rdna-d (bitrev 64 (rdna-s 0))))

(defrdnasem-hand s_bcnt0_i32_b32 32 "[RDNA2ISA] 12.3 S_BCNT0_I32_B32: count 0 bits in u32"
  (rdna-d (- 32 (popcnt 32 (rdna-s 0))))
  (rdna-set-scc (b2i (/= (- 32 (popcnt 32 (rdna-s 0))) 0))))

(defrdnasem-hand s_bcnt0_i32_b64 64 "[RDNA2ISA] 12.3 S_BCNT0_I32_B64: count 0 bits in u64"
  (rdna-d (- 64 (popcnt 64 (rdna-s 0))))
  (rdna-set-scc (b2i (/= (- 64 (popcnt 64 (rdna-s 0))) 0))))

(defrdnasem-hand s_bcnt1_i32_b32 32 "[RDNA2ISA] 12.3 S_BCNT1_I32_B32: count 1 bits in u32"
  (rdna-d (popcnt 32 (rdna-s 0)))
  (rdna-set-scc (b2i (/= (popcnt 32 (rdna-s 0)) 0))))

(defrdnasem-hand s_bcnt1_i32_b64 64 "[RDNA2ISA] 12.3 S_BCNT1_I32_B64: count 1 bits in u64"
  (rdna-d (popcnt 64 (rdna-s 0)))
  (rdna-set-scc (b2i (/= (popcnt 64 (rdna-s 0)) 0))))

(defrdnasem-hand s_ff0_i32_b32 32 "[RDNA2ISA] 12.3 S_FF0_I32_B32: find first 0 bit from LSB, -1 if none"
  (rdna-d (if (= (rdna-s 0) #xFFFFFFFF) #xFFFFFFFF (ctz 32 (wrap 32 (lognot (rdna-s 0)))))))

(defrdnasem-hand s_ff0_i32_b64 64 "[RDNA2ISA] 12.3 S_FF0_I32_B64: find first 0 bit from LSB, -1 if none"
  (rdna-d (if (= (rdna-s 0) #xFFFFFFFFFFFFFFFF) #xFFFFFFFF (ctz 64 (wrap 64 (lognot (rdna-s 0)))))))

(defrdnasem-hand s_ff1_i32_b32 32 "[RDNA2ISA] 12.3 S_FF1_I32_B32: find first 1 bit from LSB, -1 if 0"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (ctz 32 (rdna-s 0)))))

(defrdnasem-hand s_ff1_i32_b64 64 "[RDNA2ISA] 12.3 S_FF1_I32_B64: find first 1 bit from LSB, -1 if 0"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (ctz 64 (rdna-s 0)))))

(defrdnasem-hand s_ctz_i32_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_FF1_I32_B32"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (ctz 32 (rdna-s 0)))))

(defrdnasem-hand s_ctz_i32_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_FF1_I32_B64"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (ctz 64 (rdna-s 0)))))

(defrdnasem-hand s_flbit_i32_b32 32 "[RDNA2ISA] 12.3 S_FLBIT_I32_B32: count leading 0 bits, -1 if 0"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (clz 32 (rdna-s 0)))))

(defrdnasem-hand s_flbit_i32_b64 64 "[RDNA2ISA] 12.3 S_FLBIT_I32_B64: count leading 0 bits, -1 if 0"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (clz 64 (rdna-s 0)))))

(defrdnasem-hand s_clz_i32_u32 32 "[AMDMRISA] RDNA 3/4 rename of S_FLBIT_I32_B32"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (clz 32 (rdna-s 0)))))

(defrdnasem-hand s_clz_i32_u64 64 "[AMDMRISA] RDNA 3/4 rename of S_FLBIT_I32_B64"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (clz 64 (rdna-s 0)))))

(defrdnasem-hand s_flbit_i32 32 "[RDNA2ISA] 12.3 S_FLBIT_I32: count leading sign bits, -1 if all equal"
  (rdna-d (if (or (= (rdna-s 0) 0) (= (rdna-s 0) #xFFFFFFFF)) #xFFFFFFFF (cls 32 (rdna-s 0)))))

(defrdnasem-hand s_flbit_i32_i64 64 "[RDNA2ISA] 12.3 S_FLBIT_I32_I64: count leading sign bits, -1 if all equal"
  (rdna-d (if (or (= (rdna-s 0) 0) (= (rdna-s 0) #xFFFFFFFFFFFFFFFF)) #xFFFFFFFF (cls 64 (rdna-s 0)))))

(defrdnasem-hand s_cls_i32 32 "[AMDMRISA] RDNA 3/4 rename of S_FLBIT_I32"
  (rdna-d (if (or (= (rdna-s 0) 0) (= (rdna-s 0) #xFFFFFFFF)) #xFFFFFFFF (cls 32 (rdna-s 0)))))

(defrdnasem-hand s_cls_i32_i64 64 "[AMDMRISA] RDNA 3/4 rename of S_FLBIT_I32_I64"
  (rdna-d (if (or (= (rdna-s 0) 0) (= (rdna-s 0) #xFFFFFFFFFFFFFFFF)) #xFFFFFFFF (cls 64 (rdna-s 0)))))

(defrdnasem-hand s_bitset0_b32 32 "[RDNA2ISA] 12.3 S_BITSET0_B32: clear bit S0[4:0] of D"
  (rdna-d (logand (rdna-d) (wrap 32 (lognot (ash 1 (ldb (byte 5 0) (rdna-s 0))))))))

(defrdnasem-hand s_bitset0_b64 64 "[RDNA2ISA] 12.3 S_BITSET0_B64: clear bit S0[5:0] of D"
  (rdna-d (logand (rdna-d) (wrap 64 (lognot (ash 1 (ldb (byte 6 0) (rdna-s 0))))))))

(defrdnasem-hand s_bitset1_b32 32 "[RDNA2ISA] 12.3 S_BITSET1_B32: set bit S0[4:0] of D"
  (rdna-d (logior (rdna-d) (ash 1 (ldb (byte 5 0) (rdna-s 0))))))

(defrdnasem-hand s_bitset1_b64 64 "[RDNA2ISA] 12.3 S_BITSET1_B64: set bit S0[5:0] of D"
  (rdna-d (logior (rdna-d) (ash 1 (ldb (byte 6 0) (rdna-s 0))))))

(defrdnasem-hand s_bitreplicate_b64_b32 64 "[RDNA2ISA] 12.3 S_BITREPLICATE_B64_B32: replicate each bit of S0 twice"
  (rdna-d (let* ((x (ldb (byte 32 0) (rdna-s 0)))
                 (x (logand (logior x (ash x 16)) #x0000FFFF0000FFFF))
                 (x (logand (logior x (ash x 8)) #x00FF00FF00FF00FF))
                 (x (logand (logior x (ash x 4)) #x0F0F0F0F0F0F0F0F))
                 (x (logand (logior x (ash x 2)) #x3333333333333333))
                 (x (logand (logior x (ash x 1)) #x5555555555555555)))
            (logior x (ash x 1)))))

(defrdnasem-hand s_andn1_wrexec_b32 32 "[RDNA2ISA] 12.3 S_ANDN1_WREXEC_B32: D = EXEC = ~S0 & EXEC"
  (rdna-d (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-exec (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_andn2_wrexec_b32 32 "[RDNA2ISA] 12.3 S_ANDN2_WREXEC_B32: D = EXEC = S0 & ~EXEC"
  (rdna-d (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))))
  (rdna-set-exec (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))) 0))))

(defrdnasem-hand s_andn1_wrexec_b64 64 "[RDNA2ISA] 12.3 S_ANDN1_WREXEC_B64: D = EXEC = ~S0 & EXEC"
  (rdna-d (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-exec (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_andn2_wrexec_b64 64 "[RDNA2ISA] 12.3 S_ANDN2_WREXEC_B64: D = EXEC = S0 & ~EXEC"
  (rdna-d (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))))
  (rdna-set-exec (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))) 0))))

(defrdnasem-hand s_and_not0_wrexec_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ANDN1_WREXEC_B32"
  (rdna-d (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-exec (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_and_not1_wrexec_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ANDN2_WREXEC_B32"
  (rdna-d (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))))
  (rdna-set-exec (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))) 0))))

(defrdnasem-hand s_and_not0_wrexec_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ANDN1_WREXEC_B64"
  (rdna-d (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-exec (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_and_not1_wrexec_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ANDN2_WREXEC_B64"
  (rdna-d (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))))
  (rdna-set-exec (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))) 0))))

(defrdnasem-hand s_and_not0_saveexec_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ANDN1_SAVEEXEC_B32"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logand (wrap 32 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_and_not1_saveexec_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ANDN2_SAVEEXEC_B32"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 32 (lognot (rdna-exec)))) 0))))

(defrdnasem-hand s_and_not0_saveexec_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ANDN1_SAVEEXEC_B64"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logand (wrap 64 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_and_not1_saveexec_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ANDN2_SAVEEXEC_B64"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logand (rdna-s 0) (wrap 64 (lognot (rdna-exec)))) 0))))

(defrdnasem-hand s_or_not0_saveexec_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ORN1_SAVEEXEC_B32"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logior (wrap 32 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logior (wrap 32 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_or_not1_saveexec_b32 32 "[AMDMRISA] RDNA 3/4 rename of S_ORN2_SAVEEXEC_B32"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logior (rdna-s 0) (wrap 32 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logior (rdna-s 0) (wrap 32 (lognot (rdna-exec)))) 0))))

(defrdnasem-hand s_or_not0_saveexec_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ORN1_SAVEEXEC_B64"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logior (wrap 64 (lognot (rdna-s 0))) (rdna-exec)))
  (rdna-set-scc (b2i (/= (logior (wrap 64 (lognot (rdna-s 0))) (rdna-exec)) 0))))

(defrdnasem-hand s_or_not1_saveexec_b64 64 "[AMDMRISA] RDNA 3/4 rename of S_ORN2_SAVEEXEC_B64"
  (rdna-d (rdna-exec))
  (rdna-set-exec (logior (rdna-s 0) (wrap 64 (lognot (rdna-exec)))))
  (rdna-set-scc (b2i (/= (logior (rdna-s 0) (wrap 64 (lognot (rdna-exec)))) 0))))

;; ---- VOP2 hand semantics ----
(defrdnasem-hand v_min_f32 32 "[RDNA2ISA] 12.7 V_MIN_F32: IEEE minNum (quiet NaN gives the other)"
  (rdna-d (fminnum :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_max_f32 32 "[RDNA2ISA] 12.7 V_MAX_F32: IEEE maxNum (quiet NaN gives the other)"
  (rdna-d (fmaxnum :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_min_f16 16 "[RDNA2ISA] 12.7 V_MIN_F16: binary16 minNum"
  (rdna-d (fminnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))

(defrdnasem-hand v_max_f16 16 "[RDNA2ISA] 12.7 V_MAX_F16: binary16 maxNum"
  (rdna-d (fmaxnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))

(defrdnasem-hand v_cvt_pk_rtz_f16_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_CVT_PKRTZ_F16_F32"
  (rdna-d (logior (ash (ldb (byte 16 0) (fcvt :f16 :f32 :rtz (rdna-s 1))) 16)
                  (ldb (byte 16 0) (fcvt :f16 :f32 :rtz (rdna-s 0))))))

(defrdnasem-hand v_dot2c_f32_f16 32 "[RDNA2ISA] 12.7 V_DOT2C_F32_F16: dot2 of packed f16 + D.f32"
  (rdna-d (fadd :f32 :rne
                (fadd :f32 :rne
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))))
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 1)))))
                (rdna-d))))

(defrdnasem-hand v_dot2acc_f32_f16 32 "[AMDMRISA] RDNA 3/4 rename of V_DOT2C_F32_F16"
  (rdna-d (fadd :f32 :rne
                (fadd :f32 :rne
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))))
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 1)))))
                (rdna-d))))

(defrdnasem-hand v_dot4c_i32_i8 32 "[RDNA2ISA] 12.7 V_DOT4C_I32_I8: signed 4-byte dot product + D"
  (rdna-d (wrap 32 (+ (* (sext 8 (ldb (byte 8 0) (rdna-s 0))) (sext 8 (ldb (byte 8 0) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 8) (rdna-s 0))) (sext 8 (ldb (byte 8 8) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 16) (rdna-s 0))) (sext 8 (ldb (byte 8 16) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 24) (rdna-s 0))) (sext 8 (ldb (byte 8 24) (rdna-s 1))))
                      (sext 32 (rdna-d))))))

(defrdnasem-hand v_mul_dx9_zero_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_MUL_LEGACY_F32"
  (rdna-d (rdna-mul-dx9 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_fmac_dx9_zero_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_FMAC_LEGACY_F32"
  (rdna-d (fadd :f32 :rne (rdna-mul-dx9 (rdna-s 0) (rdna-s 1)) (rdna-d))))

(defrdnasem-hand v_pk_fmac_f16 32 "[RDNA2ISA] 12.7 V_PK_FMAC_F16: packed binary16 fmac with D"
  (rdna-d (logior (ash (ldb (byte 16 0) (ffma :f16 :rne (ldb (byte 16 16) (rdna-s 0))
                                              (ldb (byte 16 16) (rdna-s 1)) (ldb (byte 16 16) (rdna-d))))
                       16)
                  (ldb (byte 16 0) (ffma :f16 :rne (ldb (byte 16 0) (rdna-s 0))
                                         (ldb (byte 16 0) (rdna-s 1)) (ldb (byte 16 0) (rdna-d)))))))

;; ---- VOP1 hand semantics ----
(defrdnasem-hand v_ceil_f32 32 "[RDNA2ISA] 12.8 V_CEIL_F32: round toward +infinity"
  (rdna-d (fround-int :f32 :rup (rdna-s 0))))

(defrdnasem-hand v_ceil_f16 16 "[RDNA2ISA] 12.8 V_CEIL_F16: binary16 round toward +infinity"
  (rdna-d (fround-int :f16 :rup (ldb (byte 16 0) (rdna-s 0)))))

(defrdnasem-hand v_ceil_f64 64 "[RDNA2ISA] 12.8 V_CEIL_F64: binary64 round toward +infinity"
  (rdna-d (fround-int :f64 :rup (rdna-s 0))))

(defrdnasem-hand v_floor_f16 16 "[RDNA2ISA] 12.8 V_FLOOR_F16: binary16 round toward -infinity"
  (rdna-d (fround-int :f16 :rdn (ldb (byte 16 0) (rdna-s 0)))))

(defrdnasem-hand v_floor_f64 64 "[RDNA2ISA] 12.8 V_FLOOR_F64: binary64 round toward -infinity"
  (rdna-d (fround-int :f64 :rdn (rdna-s 0))))

(defrdnasem-hand v_rndne_f16 16 "[RDNA2ISA] 12.8 V_RNDNE_F16: binary16 round to nearest even"
  (rdna-d (fround-int :f16 :rne (ldb (byte 16 0) (rdna-s 0)))))

(defrdnasem-hand v_rndne_f64 64 "[RDNA2ISA] 12.8 V_RNDNE_F64: binary64 round to nearest even"
  (rdna-d (fround-int :f64 :rne (rdna-s 0))))

(defrdnasem-hand v_sin_f16 16 "[RDNA2ISA] 12.8 V_SIN_F16: sin(S0.f16 * 2 * PI)"
  (rdna-d (fcvt :f16 :f32 :rne (fsin :f32 (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                                                (fconst :f32 6.2831855))))))

(defrdnasem-hand v_cos_f16 16 "[RDNA2ISA] 12.8 V_COS_F16: cos(S0.f16 * 2 * PI)"
  (rdna-d (fcvt :f16 :f32 :rne (fcos :f32 (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                                                (fconst :f32 6.2831855))))))

(defrdnasem-hand v_bfrev_b32 32 "[RDNA2ISA] 12.8 V_BFREV_B32: reverse 32 bits"
  (rdna-d (bitrev 32 (rdna-s 0))))

(defrdnasem-hand v_ffbh_u32 32 "[RDNA2ISA] 12.8 V_FFBH_U32: count leading 0 bits, -1 if 0"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (clz 32 (rdna-s 0)))))

(defrdnasem-hand v_clz_i32_u32 32 "[AMDMRISA] RDNA 3/4 rename of V_FFBH_U32"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (clz 32 (rdna-s 0)))))

(defrdnasem-hand v_ffbl_b32 32 "[RDNA2ISA] 12.8 V_FFBL_B32: find first 1 bit from LSB, -1 if 0"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (ctz 32 (rdna-s 0)))))

(defrdnasem-hand v_ctz_i32_b32 32 "[AMDMRISA] RDNA 3/4 rename of V_FFBL_B32"
  (rdna-d (if (= (rdna-s 0) 0) #xFFFFFFFF (ctz 32 (rdna-s 0)))))

(defrdnasem-hand v_ffbh_i32 32 "[RDNA2ISA] 12.8 V_FFBH_I32: count leading sign bits, -1 if all equal"
  (rdna-d (if (or (= (rdna-s 0) 0) (= (rdna-s 0) #xFFFFFFFF)) #xFFFFFFFF (cls 32 (rdna-s 0)))))

(defrdnasem-hand v_cls_i32 32 "[AMDMRISA] RDNA 3/4 rename of V_FFBH_I32"
  (rdna-d (if (or (= (rdna-s 0) 0) (= (rdna-s 0) #xFFFFFFFF)) #xFFFFFFFF (cls 32 (rdna-s 0)))))

(defrdnasem-hand v_cvt_f16_u16 16 "[RDNA2ISA] 12.8 V_CVT_F16_U16: uint16 -> binary16"
  (rdna-d (int-to-f :f16 :rne (ldb (byte 16 0) (rdna-s 0)))))

(defrdnasem-hand v_cvt_f16_i16 16 "[RDNA2ISA] 12.8 V_CVT_F16_I16: int16 -> binary16"
  (rdna-d (int-to-f :f16 :rne (sext 16 (ldb (byte 16 0) (rdna-s 0))))))

(defrdnasem-hand v_cvt_u16_f16 16 "[RDNA2ISA] 12.8 V_CVT_U16_F16: binary16 -> uint16 (rtz, saturating)"
  (rdna-d (fcvt-to-int :f16 :rtz (ldb (byte 16 0) (rdna-s 0)) 0 65535)))

(defrdnasem-hand v_cvt_i16_f16 16 "[RDNA2ISA] 12.8 V_CVT_I16_F16: binary16 -> int16 (rtz, saturating)"
  (rdna-d (wrap 16 (fcvt-to-int :f16 :rtz (ldb (byte 16 0) (rdna-s 0)) -32768 32767))))

(defrdnasem-hand v_cvt_i32_i16 32 "[AMDMRISA] RDNA 3/4 V_CVT_I32_I16: sign-extend i16 to i32"
  (rdna-d (wrap 32 (sext 16 (ldb (byte 16 0) (rdna-s 0))))))

(defrdnasem-hand v_cvt_u32_u16 32 "[AMDMRISA] RDNA 3/4 V_CVT_U32_U16: zero-extend u16 to u32"
  (rdna-d (ldb (byte 16 0) (rdna-s 0))))

(defrdnasem-hand v_cvt_floor_i32_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_CVT_FLR_I32_F32"
  (rdna-d (wrap 32 (fcvt-to-int :f32 :rdn (rdna-s 0) -2147483648 2147483647))))

(defrdnasem-hand v_cvt_nearest_i32_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_CVT_RPI_I32_F32"
  (rdna-d (wrap 32 (fcvt-to-int :f32 :rdn (fadd :f32 :rne (rdna-s 0) (fconst :f32 0.5)) -2147483648 2147483647))))

(defrdnasem-hand v_cvt_norm_i16_f16 16 "[RDNA2ISA] 12.8 V_CVT_NORM_I16_F16: binary16 -> snorm16"
  (rdna-d (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                                                (fconst :f32 32767.0)) -32767 32767))))

(defrdnasem-hand v_cvt_norm_u16_f16 16 "[RDNA2ISA] 12.8 V_CVT_NORM_U16_F16: binary16 -> unorm16"
  (rdna-d (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                                       (fconst :f32 65535.0)) 0 65535)))

(defrdnasem-hand v_cvt_off_f32_i4 32 "[RDNA2ISA] 12.8 V_CVT_OFF_F32_I4: 4-bit signed offset / 16.0"
  (rdna-d (fmul :f32 :rne (int-to-f :f32 :rne (sext 4 (ldb (byte 4 0) (rdna-s 0)))) (fconst :f32 0.0625))))

(defrdnasem-hand v_frexp_exp_i32_f32 32 "[RDNA2ISA] 12.8 V_FREXP_EXP_I32_F32: binary32 frexp exponent"
  (rdna-d (rdna-frexp-exp :f32 (rdna-s 0) 0 32)))

(defrdnasem-hand v_frexp_mant_f32 32 "[RDNA2ISA] 12.8 V_FREXP_MANT_F32: binary32 frexp mantissa"
  (rdna-d (rdna-frexp-mant :f32 (rdna-s 0) 24 0)))

(defrdnasem-hand v_frexp_exp_i32_f64 64 "[RDNA2ISA] 12.8 V_FREXP_EXP_I32_F64: binary64 frexp exponent"
  (rdna-d (rdna-frexp-exp :f64 (rdna-s 0) 0 32)))

(defrdnasem-hand v_frexp_mant_f64 64 "[RDNA2ISA] 12.8 V_FREXP_MANT_F64: binary64 frexp mantissa"
  (rdna-d (rdna-frexp-mant :f64 (rdna-s 0) 53 0)))

(defrdnasem-hand v_frexp_exp_i16_f16 16 "[RDNA2ISA] 12.8 V_FREXP_EXP_I16_F16: binary16 frexp exponent"
  (rdna-d (rdna-frexp-exp :f16 (ldb (byte 16 0) (rdna-s 0)) 0 16)))

(defrdnasem-hand v_frexp_mant_f16 16 "[RDNA2ISA] 12.8 V_FREXP_MANT_F16: binary16 frexp mantissa"
  (rdna-d (rdna-frexp-mant :f16 (ldb (byte 16 0) (rdna-s 0)) 11 0)))

(defrdnasem-hand v_mov_b16 16 "[AMDMRISA] RDNA 3/4 V_MOV_B16: copy low 16 bits"
  (rdna-d (ldb (byte 16 0) (rdna-s 0))))

(defrdnasem-hand v_not_b16 16 "[AMDMRISA] RDNA 3/4 V_NOT_B16: bitwise NOT of low 16 bits"
  (rdna-d (wrap 16 (lognot (ldb (byte 16 0) (rdna-s 0))))))

(defrdnasem-hand v_sat_pk_u8_i16 32 "[RDNA2ISA] 12.8 V_SAT_PK_U8_I16: saturate two i16s to [0,255] and pack"
  (rdna-d (logior (ash (satu 8 (sext 16 (ldb (byte 16 16) (rdna-s 0)))) 8)
                  (satu 8 (sext 16 (ldb (byte 16 0) (rdna-s 0)))))))

(defrdnasem-hand v_nop 32 "[RDNA2ISA] 12.8 V_NOP: no operation"
  nil)

;; ---- VOPC hand semantics (completes 100% of VOPC) ----
(defrdnasem-hand v_cmp_class_f32 32 "[RDNA2ISA] 12.9 V_CMP_CLASS_F32: IEEE binary32 classification"
  (rdna-d (rdna-ieee-class :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_cmpx_class_f32 32 "[RDNA2ISA] 12.9 V_CMPX_CLASS_F32: IEEE binary32 classification -> EXEC"
  (rdna-set-exec (rdna-ieee-class :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_cmp_class_f64 64 "[RDNA2ISA] 12.9 V_CMP_CLASS_F64: IEEE binary64 classification"
  (rdna-d (rdna-ieee-class :f64 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_cmpx_class_f64 64 "[RDNA2ISA] 12.9 V_CMPX_CLASS_F64: IEEE binary64 classification -> EXEC"
  (rdna-set-exec (rdna-ieee-class :f64 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_cmp_class_f16 16 "[RDNA2ISA] 12.9 V_CMP_CLASS_F16: IEEE binary16 classification"
  (rdna-d (rdna-ieee-class :f16 (ldb (byte 16 0) (rdna-s 0)) (rdna-s 1))))

(defrdnasem-hand v_cmpx_class_f16 16 "[RDNA2ISA] 12.9 V_CMPX_CLASS_F16: IEEE binary16 classification -> EXEC"
  (rdna-set-exec (rdna-ieee-class :f16 (ldb (byte 16 0) (rdna-s 0)) (rdna-s 1))))

(defrdnasem-hand v_cmp_t_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_CMP_TRU_F32"
  (rdna-d (fconst :f32 1.0)))

(defrdnasem-hand v_cmp_t_f64 64 "[AMDMRISA] RDNA 3/4 rename of V_CMP_TRU_F64"
  (rdna-d 1))

(defrdnasem-hand v_cmp_t_f16 16 "[AMDMRISA] RDNA 3/4 rename of V_CMP_TRU_F16"
  (rdna-d 1))

(defrdnasem-hand v_cmpx_t_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_CMPX_TRU_F32"
  (rdna-set-exec 1))

(defrdnasem-hand v_cmpx_t_f64 64 "[AMDMRISA] RDNA 3/4 rename of V_CMPX_TRU_F64"
  (rdna-set-exec 1))

(defrdnasem-hand v_cmpx_t_f16 16 "[AMDMRISA] RDNA 3/4 rename of V_CMPX_TRU_F16"
  (rdna-set-exec 1))

;; ---- VOP3A hand semantics ----
(defrdnasem-hand v_min_f64 64 "[RDNA2ISA] 12.12 V_MIN_F64: binary64 minNum"
  (rdna-d (fminnum :f64 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_max_f64 64 "[RDNA2ISA] 12.12 V_MAX_F64: binary64 maxNum"
  (rdna-d (fmaxnum :f64 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_min3_f32 32 "[RDNA2ISA] 12.12 V_MIN3_F32: minNum(S0, S1, S2)"
  (rdna-d (fminnum :f32 (fminnum :f32 (rdna-s 0) (rdna-s 1)) (rdna-s 2))))

(defrdnasem-hand v_max3_f32 32 "[RDNA2ISA] 12.12 V_MAX3_F32: maxNum(S0, S1, S2)"
  (rdna-d (fmaxnum :f32 (fmaxnum :f32 (rdna-s 0) (rdna-s 1)) (rdna-s 2))))

(defrdnasem-hand v_min3_f16 16 "[RDNA2ISA] 12.12 V_MIN3_F16: binary16 minNum(S0, S1, S2)"
  (rdna-d (fminnum :f16 (fminnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))
                   (ldb (byte 16 0) (rdna-s 2)))))

(defrdnasem-hand v_max3_f16 16 "[RDNA2ISA] 12.12 V_MAX3_F16: binary16 maxNum(S0, S1, S2)"
  (rdna-d (fmaxnum :f16 (fmaxnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))
                   (ldb (byte 16 0) (rdna-s 2)))))

(defrdnasem-hand v_med3_f16 16 "[RDNA2ISA] 12.12 V_MED3_F16: binary16 median of 3"
  (rdna-d (let ((a (ldb (byte 16 0) (rdna-s 0))) (b (ldb (byte 16 0) (rdna-s 1))) (c (ldb (byte 16 0) (rdna-s 2))))
            (if (/= (logior (funord :f16 a a) (funord :f16 b b) (funord :f16 c c)) 0)
                (fminnum :f16 (fminnum :f16 a b) c)
                (fmaxnum :f16 (fminnum :f16 a b) (fminnum :f16 (fmaxnum :f16 a b) c))))))

(defrdnasem-hand v_min3_i32 32 "[RDNA2ISA] 12.12 V_MIN3_I32: signed 32-bit min of 3"
  (rdna-d (wrap 32 (min (sext 32 (rdna-s 0)) (min (sext 32 (rdna-s 1)) (sext 32 (rdna-s 2)))))))

(defrdnasem-hand v_max3_i32 32 "[RDNA2ISA] 12.12 V_MAX3_I32: signed 32-bit max of 3"
  (rdna-d (wrap 32 (max (sext 32 (rdna-s 0)) (max (sext 32 (rdna-s 1)) (sext 32 (rdna-s 2)))))))

(defrdnasem-hand v_min3_u32 32 "[RDNA2ISA] 12.12 V_MIN3_U32: unsigned 32-bit min of 3"
  (rdna-d (min (rdna-s 0) (min (rdna-s 1) (rdna-s 2)))))

(defrdnasem-hand v_max3_u32 32 "[RDNA2ISA] 12.12 V_MAX3_U32: unsigned 32-bit max of 3"
  (rdna-d (max (rdna-s 0) (max (rdna-s 1) (rdna-s 2)))))

(defrdnasem-hand v_med3_i32 32 "[RDNA2ISA] 12.12 V_MED3_I32: signed 32-bit median of 3"
  (rdna-d (let ((a (sext 32 (rdna-s 0))) (b (sext 32 (rdna-s 1))) (c (sext 32 (rdna-s 2))))
            (wrap 32 (max (min a b) (min (max a b) c))))))

(defrdnasem-hand v_med3_u32 32 "[RDNA2ISA] 12.12 V_MED3_U32: unsigned 32-bit median of 3"
  (rdna-d (let ((a (rdna-s 0)) (b (rdna-s 1)) (c (rdna-s 2)))
            (max (min a b) (min (max a b) c)))))

(defrdnasem-hand v_min3_i16 16 "[RDNA2ISA] 12.12 V_MIN3_I16: signed 16-bit min of 3"
  (rdna-d (wrap 16 (min (sext 16 (ldb (byte 16 0) (rdna-s 0)))
                        (min (sext 16 (ldb (byte 16 0) (rdna-s 1))) (sext 16 (ldb (byte 16 0) (rdna-s 2))))))))

(defrdnasem-hand v_max3_i16 16 "[RDNA2ISA] 12.12 V_MAX3_I16: signed 16-bit max of 3"
  (rdna-d (wrap 16 (max (sext 16 (ldb (byte 16 0) (rdna-s 0)))
                        (max (sext 16 (ldb (byte 16 0) (rdna-s 1))) (sext 16 (ldb (byte 16 0) (rdna-s 2))))))))

(defrdnasem-hand v_min3_u16 16 "[RDNA2ISA] 12.12 V_MIN3_U16: unsigned 16-bit min of 3"
  (rdna-d (min (ldb (byte 16 0) (rdna-s 0)) (min (ldb (byte 16 0) (rdna-s 1)) (ldb (byte 16 0) (rdna-s 2))))))

(defrdnasem-hand v_max3_u16 16 "[RDNA2ISA] 12.12 V_MAX3_U16: unsigned 16-bit max of 3"
  (rdna-d (max (ldb (byte 16 0) (rdna-s 0)) (max (ldb (byte 16 0) (rdna-s 1)) (ldb (byte 16 0) (rdna-s 2))))))

(defrdnasem-hand v_med3_i16 16 "[RDNA2ISA] 12.12 V_MED3_I16: signed 16-bit median of 3"
  (rdna-d (let ((a (sext 16 (ldb (byte 16 0) (rdna-s 0))))
                (b (sext 16 (ldb (byte 16 0) (rdna-s 1))))
                (c (sext 16 (ldb (byte 16 0) (rdna-s 2)))))
            (wrap 16 (max (min a b) (min (max a b) c))))))

(defrdnasem-hand v_med3_u16 16 "[RDNA2ISA] 12.12 V_MED3_U16: unsigned 16-bit median of 3"
  (rdna-d (let ((a (ldb (byte 16 0) (rdna-s 0))) (b (ldb (byte 16 0) (rdna-s 1))) (c (ldb (byte 16 0) (rdna-s 2))))
            (max (min a b) (min (max a b) c)))))

(defrdnasem-hand v_minmax_f32 32 "[AMDMRISA] RDNA 3/4 V_MINMAX_F32: maxNum(minNum(S0, S1), S2)"
  (rdna-d (fmaxnum :f32 (fminnum :f32 (rdna-s 0) (rdna-s 1)) (rdna-s 2))))

(defrdnasem-hand v_maxmin_f32 32 "[AMDMRISA] RDNA 3/4 V_MAXMIN_F32: minNum(maxNum(S0, S1), S2)"
  (rdna-d (fminnum :f32 (fmaxnum :f32 (rdna-s 0) (rdna-s 1)) (rdna-s 2))))

(defrdnasem-hand v_minmax_f16 16 "[AMDMRISA] RDNA 3/4 V_MINMAX_F16: binary16 maxNum(minNum(S0, S1), S2)"
  (rdna-d (fmaxnum :f16 (fminnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))
                   (ldb (byte 16 0) (rdna-s 2)))))

(defrdnasem-hand v_maxmin_f16 16 "[AMDMRISA] RDNA 3/4 V_MAXMIN_F16: binary16 minNum(maxNum(S0, S1), S2)"
  (rdna-d (fminnum :f16 (fmaxnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))
                   (ldb (byte 16 0) (rdna-s 2)))))

(defrdnasem-hand v_minmax_i32 32 "[AMDMRISA] RDNA 3/4 V_MINMAX_I32: max(min(S0, S1), S2)"
  (rdna-d (wrap 32 (max (min (sext 32 (rdna-s 0)) (sext 32 (rdna-s 1))) (sext 32 (rdna-s 2))))))

(defrdnasem-hand v_maxmin_i32 32 "[AMDMRISA] RDNA 3/4 V_MAXMIN_I32: min(max(S0, S1), S2)"
  (rdna-d (wrap 32 (min (max (sext 32 (rdna-s 0)) (sext 32 (rdna-s 1))) (sext 32 (rdna-s 2))))))

(defrdnasem-hand v_minmax_u32 32 "[AMDMRISA] RDNA 3/4 V_MINMAX_U32: max(min(S0, S1), S2)"
  (rdna-d (max (min (rdna-s 0) (rdna-s 1)) (rdna-s 2))))

(defrdnasem-hand v_maxmin_u32 32 "[AMDMRISA] RDNA 3/4 V_MAXMIN_U32: min(max(S0, S1), S2)"
  (rdna-d (min (max (rdna-s 0) (rdna-s 1)) (rdna-s 2))))

(defrdnasem-hand v_bcnt_u32_b32 32 "[RDNA2ISA] 12.12 V_BCNT_U32_B32: popcnt(S0) + S1"
  (rdna-d (wrap 32 (+ (popcnt 32 (rdna-s 0)) (rdna-s 1)))))

(defrdnasem-hand v_sad_u32 32 "[RDNA2ISA] 12.12 V_SAD_U32: |S0 - S1| + S2 (unsigned)"
  (rdna-d (wrap 32 (+ (absdiff 32 (rdna-s 0) (rdna-s 1) :unsigned) (rdna-s 2)))))

(defrdnasem-hand v_sad_u8 32 "[RDNA2ISA] 12.12 V_SAD_U8: sum of 4 unsigned byte |S0_i - S1_i| + S2"
  (rdna-d (wrap 32 (+ (absdiff 8 (ldb (byte 8 0) (rdna-s 0)) (ldb (byte 8 0) (rdna-s 1)) :unsigned)
                      (absdiff 8 (ldb (byte 8 8) (rdna-s 0)) (ldb (byte 8 8) (rdna-s 1)) :unsigned)
                      (absdiff 8 (ldb (byte 8 16) (rdna-s 0)) (ldb (byte 8 16) (rdna-s 1)) :unsigned)
                      (absdiff 8 (ldb (byte 8 24) (rdna-s 0)) (ldb (byte 8 24) (rdna-s 1)) :unsigned)
                      (rdna-s 2)))))

(defrdnasem-hand v_sad_hi_u8 32 "[RDNA2ISA] 12.12 V_SAD_HI_U8: (sum of 4 byte |S0_i - S1_i| << 16) + S2"
  (rdna-d (wrap 32 (+ (ash (+ (absdiff 8 (ldb (byte 8 0) (rdna-s 0)) (ldb (byte 8 0) (rdna-s 1)) :unsigned)
                              (absdiff 8 (ldb (byte 8 8) (rdna-s 0)) (ldb (byte 8 8) (rdna-s 1)) :unsigned)
                              (absdiff 8 (ldb (byte 8 16) (rdna-s 0)) (ldb (byte 8 16) (rdna-s 1)) :unsigned)
                              (absdiff 8 (ldb (byte 8 24) (rdna-s 0)) (ldb (byte 8 24) (rdna-s 1)) :unsigned))
                           16)
                      (rdna-s 2)))))

(defrdnasem-hand v_sad_u16 32 "[RDNA2ISA] 12.12 V_SAD_U16: sum of 2 unsigned short |S0_i - S1_i| + S2"
  (rdna-d (wrap 32 (+ (absdiff 16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)) :unsigned)
                      (absdiff 16 (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)) :unsigned)
                      (rdna-s 2)))))

(defrdnasem-hand v_msad_u8 32 "[RDNA2ISA] 12.12 V_MSAD_U8: masked 4-byte SAD (skip where S1_i == 0) + S2"
  (rdna-d (wrap 32 (+ (if (= (ldb (byte 8 0) (rdna-s 1)) 0) 0
                          (absdiff 8 (ldb (byte 8 0) (rdna-s 0)) (ldb (byte 8 0) (rdna-s 1)) :unsigned))
                      (if (= (ldb (byte 8 8) (rdna-s 1)) 0) 0
                          (absdiff 8 (ldb (byte 8 8) (rdna-s 0)) (ldb (byte 8 8) (rdna-s 1)) :unsigned))
                      (if (= (ldb (byte 8 16) (rdna-s 1)) 0) 0
                          (absdiff 8 (ldb (byte 8 16) (rdna-s 0)) (ldb (byte 8 16) (rdna-s 1)) :unsigned))
                      (if (= (ldb (byte 8 24) (rdna-s 1)) 0) 0
                          (absdiff 8 (ldb (byte 8 24) (rdna-s 0)) (ldb (byte 8 24) (rdna-s 1)) :unsigned))
                      (rdna-s 2)))))

(defrdnasem-hand v_lerp_u8 32 "[RDNA2ISA] 12.12 V_LERP_U8: packed 4-byte (S0_i + S1_i + S2_i[0]) >> 1"
  (rdna-d (logior (ldb (byte 8 0) (ash (+ (ldb (byte 8 0) (rdna-s 0)) (ldb (byte 8 0) (rdna-s 1))
                                          (ldb (byte 1 0) (rdna-s 2))) -1))
                  (ash (ldb (byte 8 0) (ash (+ (ldb (byte 8 8) (rdna-s 0)) (ldb (byte 8 8) (rdna-s 1))
                                               (ldb (byte 1 8) (rdna-s 2))) -1)) 8)
                  (ash (ldb (byte 8 0) (ash (+ (ldb (byte 8 16) (rdna-s 0)) (ldb (byte 8 16) (rdna-s 1))
                                               (ldb (byte 1 16) (rdna-s 2))) -1)) 16)
                  (ash (ldb (byte 8 0) (ash (+ (ldb (byte 8 24) (rdna-s 0)) (ldb (byte 8 24) (rdna-s 1))
                                               (ldb (byte 1 24) (rdna-s 2))) -1)) 24))))

(defrdnasem-hand v_perm_b32 32 "[RDNA2ISA] 12.12 V_PERM_B32: byte permute over {S0, S1} by S2"
  (rdna-d (let ((hi (rdna-s 0)) (lo (rdna-s 1)) (sel (rdna-s 2)))
            (logior (let ((k (ldb (byte 8 0) sel)))
                      (cond ((< k 4) (ldb (byte 8 (* 8 k)) lo))
                            ((< k 8) (ldb (byte 8 (* 8 (- k 4))) hi))
                            ((= k 8) (if (logbitp 7 lo) #xFF 0))
                            ((= k 9) (if (logbitp 15 lo) #xFF 0))
                            ((= k 10) (if (logbitp 23 lo) #xFF 0))
                            ((= k 11) (if (logbitp 31 lo) #xFF 0))
                            ((= k 12) 0)
                            (t #xFF)))
                    (ash (let ((k (ldb (byte 8 8) sel)))
                           (cond ((< k 4) (ldb (byte 8 (* 8 k)) lo))
                                 ((< k 8) (ldb (byte 8 (* 8 (- k 4))) hi))
                                 ((= k 8) (if (logbitp 7 lo) #xFF 0))
                                 ((= k 9) (if (logbitp 15 lo) #xFF 0))
                                 ((= k 10) (if (logbitp 23 lo) #xFF 0))
                                 ((= k 11) (if (logbitp 31 lo) #xFF 0))
                                 ((= k 12) 0)
                                 (t #xFF))) 8)
                    (ash (let ((k (ldb (byte 8 16) sel)))
                           (cond ((< k 4) (ldb (byte 8 (* 8 k)) lo))
                                 ((< k 8) (ldb (byte 8 (* 8 (- k 4))) hi))
                                 ((= k 8) (if (logbitp 7 lo) #xFF 0))
                                 ((= k 9) (if (logbitp 15 lo) #xFF 0))
                                 ((= k 10) (if (logbitp 23 lo) #xFF 0))
                                 ((= k 11) (if (logbitp 31 lo) #xFF 0))
                                 ((= k 12) 0)
                                 (t #xFF))) 16)
                    (ash (let ((k (ldb (byte 8 24) sel)))
                           (cond ((< k 4) (ldb (byte 8 (* 8 k)) lo))
                                 ((< k 8) (ldb (byte 8 (* 8 (- k 4))) hi))
                                 ((= k 8) (if (logbitp 7 lo) #xFF 0))
                                 ((= k 9) (if (logbitp 15 lo) #xFF 0))
                                 ((= k 10) (if (logbitp 23 lo) #xFF 0))
                                 ((= k 11) (if (logbitp 31 lo) #xFF 0))
                                 ((= k 12) 0)
                                 (t #xFF))) 24)))))

(defrdnasem-hand v_and_b16 16 "[AMDMRISA] RDNA 3/4 V_AND_B16: bitwise AND of low 16 bits"
  (rdna-d (logand (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))

(defrdnasem-hand v_or_b16 16 "[AMDMRISA] RDNA 3/4 V_OR_B16: bitwise OR of low 16 bits"
  (rdna-d (logior (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))

(defrdnasem-hand v_xor_b16 16 "[AMDMRISA] RDNA 3/4 V_XOR_B16: bitwise XOR of low 16 bits"
  (rdna-d (logxor (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))

(defrdnasem-hand v_cndmask_b16 16 "[AMDMRISA] RDNA 3/4 V_CNDMASK_B16: select low 16 bits by VCC"
  (rdna-d (if (/= (rdna-vcc) 0) (ldb (byte 16 0) (rdna-s 1)) (ldb (byte 16 0) (rdna-s 0)))))

(defrdnasem-hand v_pack_b32_f16 32 "[RDNA2ISA] 12.12 V_PACK_B32_F16: {S1[15:0], S0[15:0]}"
  (rdna-d (logior (ash (ldb (byte 16 0) (rdna-s 1)) 16) (ldb (byte 16 0) (rdna-s 0)))))

(defrdnasem-hand v_cvt_pk_u8_f32 32 "[RDNA2ISA] 12.12 V_CVT_PK_U8_F32: insert f32->u8 into byte S1[1:0] of S2"
  (rdna-d (let ((sh (* 8 (ldb (byte 2 0) (rdna-s 1))))
                (b (fcvt-to-int :f32 :rtz (rdna-s 0) 0 255)))
            (logior (logand (rdna-s 2) (wrap 32 (lognot (ash #xFF sh)))) (ash b sh)))))

(defrdnasem-hand v_cvt_pk_u16_u32 32 "[RDNA2ISA] 12.12 V_CVT_PK_U16_U32: pack two clamped u16s from u32"
  (rdna-d (logior (ash (satu 16 (rdna-s 1)) 16) (satu 16 (rdna-s 0)))))

(defrdnasem-hand v_cvt_pk_i16_i32 32 "[RDNA2ISA] 12.12 V_CVT_PK_I16_I32: pack two clamped i16s from i32"
  (rdna-d (logior (ash (wrap 16 (sats 16 (sext 32 (rdna-s 1)))) 16)
                  (wrap 16 (sats 16 (sext 32 (rdna-s 0)))))))

(defrdnasem-hand v_cvt_pk_u16_f32 32 "[RDNA2ISA] 12.12 V_CVT_PK_U16_F32: pack two f32->u16"
  (rdna-d (logior (ash (fcvt-to-int :f32 :rtz (rdna-s 1) 0 65535) 16)
                  (fcvt-to-int :f32 :rtz (rdna-s 0) 0 65535))))

(defrdnasem-hand v_cvt_pk_i16_f32 32 "[RDNA2ISA] 12.12 V_CVT_PK_I16_F32: pack two f32->i16"
  (rdna-d (logior (ash (wrap 16 (fcvt-to-int :f32 :rtz (rdna-s 1) -32768 32767)) 16)
                  (wrap 16 (fcvt-to-int :f32 :rtz (rdna-s 0) -32768 32767)))))

(defrdnasem-hand v_cvt_pknorm_i16_f32 32 "[RDNA2ISA] 12.12 V_CVT_PKNORM_I16_F32: pack two f32->snorm16"
  (rdna-d (logior (ash (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 1) (fconst :f32 32767.0)) -32767 32767)) 16)
                  (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 0) (fconst :f32 32767.0)) -32767 32767)))))

(defrdnasem-hand v_cvt_pknorm_u16_f32 32 "[RDNA2ISA] 12.12 V_CVT_PKNORM_U16_F32: pack two f32->unorm16"
  (rdna-d (logior (ash (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 1) (fconst :f32 65535.0)) 0 65535) 16)
                  (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 0) (fconst :f32 65535.0)) 0 65535))))

(defrdnasem-hand v_cvt_pknorm_i16_f16 32 "[RDNA2ISA] 12.12 V_CVT_PKNORM_I16_F16: pack two f16->snorm16"
  (rdna-d (logior (ash (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))) (fconst :f32 32767.0)) -32767 32767)) 16)
                  (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0))) (fconst :f32 32767.0)) -32767 32767)))))

(defrdnasem-hand v_cvt_pknorm_u16_f16 32 "[RDNA2ISA] 12.12 V_CVT_PKNORM_U16_F16: pack two f16->unorm16"
  (rdna-d (logior (ash (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))) (fconst :f32 65535.0)) 0 65535) 16)
                  (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0))) (fconst :f32 65535.0)) 0 65535))))

(defrdnasem-hand v_cvt_pk_norm_i16_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_CVT_PKNORM_I16_F32"
  (rdna-d (logior (ash (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 1) (fconst :f32 32767.0)) -32767 32767)) 16)
                  (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 0) (fconst :f32 32767.0)) -32767 32767)))))

(defrdnasem-hand v_cvt_pk_norm_u16_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_CVT_PKNORM_U16_F32"
  (rdna-d (logior (ash (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 1) (fconst :f32 65535.0)) 0 65535) 16)
                  (fcvt-to-int :f32 :rne (fmul :f32 :rne (rdna-s 0) (fconst :f32 65535.0)) 0 65535))))

(defrdnasem-hand v_cvt_pk_norm_i16_f16 32 "[AMDMRISA] RDNA 3/4 rename of V_CVT_PKNORM_I16_F16"
  (rdna-d (logior (ash (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))) (fconst :f32 32767.0)) -32767 32767)) 16)
                  (wrap 16 (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0))) (fconst :f32 32767.0)) -32767 32767)))))

(defrdnasem-hand v_cvt_pk_norm_u16_f16 32 "[AMDMRISA] RDNA 3/4 rename of V_CVT_PKNORM_U16_F16"
  (rdna-d (logior (ash (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))) (fconst :f32 65535.0)) 0 65535) 16)
                  (fcvt-to-int :f32 :rne (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0))) (fconst :f32 65535.0)) 0 65535))))

(defrdnasem-hand v_fma_dx9_zero_f32 32 "[AMDMRISA] RDNA 3/4 rename of V_FMA_LEGACY_F32"
  (rdna-d (fadd :f32 :rne (rdna-mul-dx9 (rdna-s 0) (rdna-s 1)) (rdna-s 2))))

(defrdnasem-hand v_cubeid_f32 32 "[RDNA2ISA] 12.12 V_CUBEID_F32: cubemap face ID (0..5)"
  (rdna-d (let ((ax (fabs :f32 (rdna-s 0))) (ay (fabs :f32 (rdna-s 1))) (az (fabs :f32 (rdna-s 2))))
            (cond ((and (/= (fle :f32 ax az) 0) (/= (fle :f32 ay az) 0))
                   (if (/= (fsign :f32 (rdna-s 2)) 0) (fconst :f32 5.0) (fconst :f32 4.0)))
                  ((/= (fle :f32 ax ay) 0)
                   (if (/= (fsign :f32 (rdna-s 1)) 0) (fconst :f32 3.0) (fconst :f32 2.0)))
                  (t (if (/= (fsign :f32 (rdna-s 0)) 0) (fconst :f32 1.0) (fconst :f32 0.0)))))))

(defrdnasem-hand v_cubema_f32 32 "[RDNA2ISA] 12.12 V_CUBEMA_F32: 2 * major axis magnitude"
  (rdna-d (let ((ax (fabs :f32 (rdna-s 0))) (ay (fabs :f32 (rdna-s 1))) (az (fabs :f32 (rdna-s 2))))
            (fmul :f32 :rne (fconst :f32 2.0) (fmaxnum :f32 (fmaxnum :f32 ax ay) az)))))

(defrdnasem-hand v_cubesc_f32 32 "[RDNA2ISA] 12.12 V_CUBESC_F32: cubemap S coordinate"
  (rdna-d (let ((ax (fabs :f32 (rdna-s 0))) (ay (fabs :f32 (rdna-s 1))) (az (fabs :f32 (rdna-s 2))))
            (cond ((and (/= (fle :f32 ax az) 0) (/= (fle :f32 ay az) 0))
                   (if (/= (fsign :f32 (rdna-s 2)) 0) (fneg :f32 (rdna-s 0)) (rdna-s 0)))
                  ((/= (fle :f32 ax ay) 0) (rdna-s 0))
                  (t (if (/= (fsign :f32 (rdna-s 0)) 0) (rdna-s 2) (fneg :f32 (rdna-s 2))))))))

(defrdnasem-hand v_cubetc_f32 32 "[RDNA2ISA] 12.12 V_CUBETC_F32: cubemap T coordinate"
  (rdna-d (let ((ax (fabs :f32 (rdna-s 0))) (ay (fabs :f32 (rdna-s 1))) (az (fabs :f32 (rdna-s 2))))
            (cond ((and (/= (fle :f32 ax az) 0) (/= (fle :f32 ay az) 0)) (fneg :f32 (rdna-s 1)))
                  ((/= (fle :f32 ax ay) 0)
                   (if (/= (fsign :f32 (rdna-s 1)) 0) (fneg :f32 (rdna-s 2)) (rdna-s 2)))
                  (t (fneg :f32 (rdna-s 1)))))))

(defrdnasem-hand v_div_fmas_f32 32 "[RDNA2ISA] 12.12 V_DIV_FMAS_F32: fma scaled by 2^32 when VCC=1"
  (rdna-d (if (/= (rdna-vcc) 0)
              (ffma-scale :f32 :rne (rdna-s 0) (rdna-s 1) (rdna-s 2) 32)
              (ffma :f32 :rne (rdna-s 0) (rdna-s 1) (rdna-s 2)))))

(defrdnasem-hand v_div_fmas_f64 64 "[RDNA2ISA] 12.12 V_DIV_FMAS_F64: fma scaled by 2^64 when VCC=1"
  (rdna-d (if (/= (rdna-vcc) 0)
              (ffma-scale :f64 :rne (rdna-s 0) (rdna-s 1) (rdna-s 2) 64)
              (ffma :f64 :rne (rdna-s 0) (rdna-s 1) (rdna-s 2)))))

(defrdnasem-hand v_div_fixup_f32 32 "[RDNA2ISA] 12.12 V_DIV_FIXUP_F32: IEEE binary32 division fixup"
  (rdna-d (rdna-div-fixup :f32 (rdna-s 0) (rdna-s 1) (rdna-s 2))))

(defrdnasem-hand v_div_fixup_f64 64 "[RDNA2ISA] 12.12 V_DIV_FIXUP_F64: IEEE binary64 division fixup"
  (rdna-d (rdna-div-fixup :f64 (rdna-s 0) (rdna-s 1) (rdna-s 2))))

(defrdnasem-hand v_div_fixup_f16 16 "[RDNA2ISA] 12.12 V_DIV_FIXUP_F16: IEEE binary16 division fixup"
  (rdna-d (rdna-div-fixup :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1))
                          (ldb (byte 16 0) (rdna-s 2)))))

(defrdnasem-hand v_dot2_f16_f16 16 "[AMDMRISA] RDNA 3/4 V_DOT2_F16_F16: binary16 dot2 + S2.f16"
  (rdna-d (fadd :f16 :rne
                (fadd :f16 :rne
                      (fmul :f16 :rne (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))
                      (fmul :f16 :rne (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1))))
                (ldb (byte 16 0) (rdna-s 2)))))

(defrdnasem-hand v_dot2_bf16_bf16 16 "[AMDMRISA] RDNA 3/4 V_DOT2_BF16_BF16: bf16 dot2 + S2.bf16"
  (rdna-d (ldb (byte 16 16)
               (fadd :f32 :rne
                     (fadd :f32 :rne
                           (fmul :f32 :rne (rdna-bf16-to-f32 (rdna-s 0)) (rdna-bf16-to-f32 (rdna-s 1)))
                           (fmul :f32 :rne (rdna-bf16-to-f32 (ash (rdna-s 0) -16))
                                 (rdna-bf16-to-f32 (ash (rdna-s 1) -16))))
                     (rdna-bf16-to-f32 (rdna-s 2))))))

;; ---- VOP3B hand semantics (completes 100% of VOP3B) ----
(defrdnasem-hand v_mad_u64_u32 64 "[RDNA2ISA] 12.12 V_MAD_U64_U32: D = S0*S1 + S2, VCC = carry out"
  (rdna-d (wrap 64 (+ (* (ldb (byte 32 0) (rdna-s 0)) (ldb (byte 32 0) (rdna-s 1))) (rdna-s 2))))
  (rdna-set-vcc (carry-out 64 (* (ldb (byte 32 0) (rdna-s 0)) (ldb (byte 32 0) (rdna-s 1))) (rdna-s 2))))

(defrdnasem-hand v_mad_i64_i32 64 "[RDNA2ISA] 12.12 V_MAD_I64_I32: D = S0*S1 + S2, VCC = signed overflow"
  (rdna-d (wrap 64 (+ (* (sext 32 (rdna-s 0)) (sext 32 (rdna-s 1))) (sext 64 (rdna-s 2)))))
  (rdna-set-vcc (add-overflow 64 (wrap 64 (* (sext 32 (rdna-s 0)) (sext 32 (rdna-s 1)))) (rdna-s 2))))

(defrdnasem-hand v_div_scale_f32 32 "[RDNA2ISA] 12.12 V_DIV_SCALE_F32: pre-division scaling, VCC = scaled"
  (rdna-d (if (and (not (fzero-p :f32 (rdna-s 1))) (not (finf-p :f32 (rdna-s 1))) (not (fnan-p :f32 (rdna-s 1)))
                   (< (funit-exp :f32 (rdna-s 1)) -96))
              (fmul :f32 :rne (rdna-s 0) (fconst :f32 4294967296.0))
              (rdna-s 0)))
  (rdna-set-vcc (b2i (and (not (fzero-p :f32 (rdna-s 1))) (not (finf-p :f32 (rdna-s 1))) (not (fnan-p :f32 (rdna-s 1)))
                          (< (funit-exp :f32 (rdna-s 1)) -96)))))

(defrdnasem-hand v_div_scale_f64 64 "[RDNA2ISA] 12.12 V_DIV_SCALE_F64: pre-division scaling, VCC = scaled"
  (rdna-d (if (and (not (fzero-p :f64 (rdna-s 1))) (not (finf-p :f64 (rdna-s 1))) (not (fnan-p :f64 (rdna-s 1)))
                   (< (funit-exp :f64 (rdna-s 1)) -960))
              (fmul :f64 :rne (rdna-s 0) (fconst :f64 1.8446744073709552d19))
              (rdna-s 0)))
  (rdna-set-vcc (b2i (and (not (fzero-p :f64 (rdna-s 1))) (not (finf-p :f64 (rdna-s 1))) (not (fnan-p :f64 (rdna-s 1)))
                          (< (funit-exp :f64 (rdna-s 1)) -960)))))

;; ---- VOP3P hand semantics (all packed 16-bit, dot products, fma_mix) ----
(defrdnasem-hand v_pk_add_f16 32 "[RDNA2ISA] 12.13 V_PK_ADD_F16: packed binary16 add"
  (rdna-d (logior (ash (ldb (byte 16 0) (fadd :f16 :rne (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (ldb (byte 16 0) (fadd :f16 :rne (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_mul_f16 32 "[RDNA2ISA] 12.13 V_PK_MUL_F16: packed binary16 multiply"
  (rdna-d (logior (ash (ldb (byte 16 0) (fmul :f16 :rne (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (ldb (byte 16 0) (fmul :f16 :rne (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_fma_f16 32 "[RDNA2ISA] 12.13 V_PK_FMA_F16: packed binary16 fused multiply-add"
  (rdna-d (logior (ash (ldb (byte 16 0) (ffma :f16 :rne (ldb (byte 16 16) (rdna-s 0))
                                              (ldb (byte 16 16) (rdna-s 1)) (ldb (byte 16 16) (rdna-s 2)))) 16)
                  (ldb (byte 16 0) (ffma :f16 :rne (ldb (byte 16 0) (rdna-s 0))
                                         (ldb (byte 16 0) (rdna-s 1)) (ldb (byte 16 0) (rdna-s 2)))))))

(defrdnasem-hand v_pk_min_f16 32 "[RDNA2ISA] 12.13 V_PK_MIN_F16: packed binary16 minNum"
  (rdna-d (logior (ash (ldb (byte 16 0) (fminnum :f16 (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (ldb (byte 16 0) (fminnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_max_f16 32 "[RDNA2ISA] 12.13 V_PK_MAX_F16: packed binary16 maxNum"
  (rdna-d (logior (ash (ldb (byte 16 0) (fmaxnum :f16 (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (ldb (byte 16 0) (fmaxnum :f16 (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_add_u16 32 "[RDNA2ISA] 12.13 V_PK_ADD_U16: packed unsigned 16-bit add"
  (rdna-d (logior (ash (wrap 16 (+ (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (wrap 16 (+ (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_sub_u16 32 "[RDNA2ISA] 12.13 V_PK_SUB_U16: packed unsigned 16-bit sub"
  (rdna-d (logior (ash (wrap 16 (- (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (wrap 16 (- (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_mul_lo_u16 32 "[RDNA2ISA] 12.13 V_PK_MUL_LO_U16: packed 16-bit multiply low"
  (rdna-d (logior (ash (wrap 16 (* (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (wrap 16 (* (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_min_u16 32 "[RDNA2ISA] 12.13 V_PK_MIN_U16: packed unsigned 16-bit min"
  (rdna-d (logior (ash (min (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1))) 16)
                  (min (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1))))))

(defrdnasem-hand v_pk_max_u16 32 "[RDNA2ISA] 12.13 V_PK_MAX_U16: packed unsigned 16-bit max"
  (rdna-d (logior (ash (max (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1))) 16)
                  (max (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1))))))

(defrdnasem-hand v_pk_add_i16 32 "[RDNA2ISA] 12.13 V_PK_ADD_I16: packed signed 16-bit add"
  (rdna-d (logior (ash (wrap 16 (+ (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (wrap 16 (+ (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_sub_i16 32 "[RDNA2ISA] 12.13 V_PK_SUB_I16: packed signed 16-bit sub"
  (rdna-d (logior (ash (wrap 16 (- (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))) 16)
                  (wrap 16 (- (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))))))

(defrdnasem-hand v_pk_min_i16 32 "[RDNA2ISA] 12.13 V_PK_MIN_I16: packed signed 16-bit min"
  (rdna-d (logior (ash (wrap 16 (min (sext 16 (ldb (byte 16 16) (rdna-s 0))) (sext 16 (ldb (byte 16 16) (rdna-s 1))))) 16)
                  (wrap 16 (min (sext 16 (ldb (byte 16 0) (rdna-s 0))) (sext 16 (ldb (byte 16 0) (rdna-s 1))))))))

(defrdnasem-hand v_pk_max_i16 32 "[RDNA2ISA] 12.13 V_PK_MAX_I16: packed signed 16-bit max"
  (rdna-d (logior (ash (wrap 16 (max (sext 16 (ldb (byte 16 16) (rdna-s 0))) (sext 16 (ldb (byte 16 16) (rdna-s 1))))) 16)
                  (wrap 16 (max (sext 16 (ldb (byte 16 0) (rdna-s 0))) (sext 16 (ldb (byte 16 0) (rdna-s 1))))))))

(defrdnasem-hand v_pk_lshlrev_b16 32 "[RDNA2ISA] 12.13 V_PK_LSHLREV_B16: packed 16-bit logical shift left"
  (rdna-d (logior (ash (wrap 16 (ash (ldb (byte 16 16) (rdna-s 1)) (ldb (byte 4 16) (rdna-s 0)))) 16)
                  (wrap 16 (ash (ldb (byte 16 0) (rdna-s 1)) (ldb (byte 4 0) (rdna-s 0)))))))

(defrdnasem-hand v_pk_lshrrev_b16 32 "[RDNA2ISA] 12.13 V_PK_LSHRREV_B16: packed 16-bit logical shift right"
  (rdna-d (logior (ash (ash (ldb (byte 16 16) (rdna-s 1)) (- (ldb (byte 4 16) (rdna-s 0)))) 16)
                  (ash (ldb (byte 16 0) (rdna-s 1)) (- (ldb (byte 4 0) (rdna-s 0)))))))

(defrdnasem-hand v_pk_ashrrev_i16 32 "[RDNA2ISA] 12.13 V_PK_ASHRREV_I16: packed 16-bit arithmetic shift right"
  (rdna-d (logior (ash (wrap 16 (ash (sext 16 (ldb (byte 16 16) (rdna-s 1))) (- (ldb (byte 4 16) (rdna-s 0))))) 16)
                  (wrap 16 (ash (sext 16 (ldb (byte 16 0) (rdna-s 1))) (- (ldb (byte 4 0) (rdna-s 0))))))))

(defrdnasem-hand v_pk_mad_i16 32 "[RDNA2ISA] 12.13 V_PK_MAD_I16: packed signed 16-bit multiply-add"
  (rdna-d (logior (ash (wrap 16 (+ (* (sext 16 (ldb (byte 16 16) (rdna-s 0))) (sext 16 (ldb (byte 16 16) (rdna-s 1))))
                                   (sext 16 (ldb (byte 16 16) (rdna-s 2))))) 16)
                  (wrap 16 (+ (* (sext 16 (ldb (byte 16 0) (rdna-s 0))) (sext 16 (ldb (byte 16 0) (rdna-s 1))))
                              (sext 16 (ldb (byte 16 0) (rdna-s 2))))))))

(defrdnasem-hand v_pk_mad_u16 32 "[RDNA2ISA] 12.13 V_PK_MAD_U16: packed unsigned 16-bit multiply-add"
  (rdna-d (logior (ash (wrap 16 (+ (* (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))
                                   (ldb (byte 16 16) (rdna-s 2)))) 16)
                  (wrap 16 (+ (* (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))
                              (ldb (byte 16 0) (rdna-s 2)))))))

(defrdnasem-hand v_dot2_f32_f16 32 "[RDNA2ISA] 12.13 V_DOT2_F32_F16: packed f16 dot2 + S2.f32"
  (rdna-d (fadd :f32 :rne
                (fadd :f32 :rne
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))))
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 1)))))
                (rdna-s 2))))

(defrdnasem-hand v_dot2_f32_bf16 32 "[AMDMRISA] RDNA 3/4 V_DOT2_F32_BF16: packed bf16 dot2 + S2.f32"
  (rdna-d (fadd :f32 :rne
                (fadd :f32 :rne
                      (fmul :f32 :rne (rdna-bf16-to-f32 (rdna-s 0)) (rdna-bf16-to-f32 (rdna-s 1)))
                      (fmul :f32 :rne (rdna-bf16-to-f32 (ash (rdna-s 0) -16))
                            (rdna-bf16-to-f32 (ash (rdna-s 1) -16))))
                (rdna-s 2))))

(defrdnasem-hand v_dot2_i32_i16 32 "[RDNA2ISA] 12.13 V_DOT2_I32_I16: signed 2x16 dot product + S2"
  (rdna-d (wrap 32 (+ (* (sext 16 (ldb (byte 16 0) (rdna-s 0))) (sext 16 (ldb (byte 16 0) (rdna-s 1))))
                      (* (sext 16 (ldb (byte 16 16) (rdna-s 0))) (sext 16 (ldb (byte 16 16) (rdna-s 1))))
                      (sext 32 (rdna-s 2))))))

(defrdnasem-hand v_dot2_u32_u16 32 "[RDNA2ISA] 12.13 V_DOT2_U32_U16: unsigned 2x16 dot product + S2"
  (rdna-d (wrap 32 (+ (* (ldb (byte 16 0) (rdna-s 0)) (ldb (byte 16 0) (rdna-s 1)))
                      (* (ldb (byte 16 16) (rdna-s 0)) (ldb (byte 16 16) (rdna-s 1)))
                      (rdna-s 2)))))

(defrdnasem-hand v_dot4_i32_i8 32 "[RDNA2ISA] 12.13 V_DOT4_I32_I8: signed 4x8 dot product + S2"
  (rdna-d (wrap 32 (+ (* (sext 8 (ldb (byte 8 0) (rdna-s 0))) (sext 8 (ldb (byte 8 0) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 8) (rdna-s 0))) (sext 8 (ldb (byte 8 8) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 16) (rdna-s 0))) (sext 8 (ldb (byte 8 16) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 24) (rdna-s 0))) (sext 8 (ldb (byte 8 24) (rdna-s 1))))
                      (sext 32 (rdna-s 2))))))

(defrdnasem-hand v_dot4_u32_u8 32 "[RDNA2ISA] 12.13 V_DOT4_U32_U8: unsigned 4x8 dot product + S2"
  (rdna-d (wrap 32 (+ (* (ldb (byte 8 0) (rdna-s 0)) (ldb (byte 8 0) (rdna-s 1)))
                      (* (ldb (byte 8 8) (rdna-s 0)) (ldb (byte 8 8) (rdna-s 1)))
                      (* (ldb (byte 8 16) (rdna-s 0)) (ldb (byte 8 16) (rdna-s 1)))
                      (* (ldb (byte 8 24) (rdna-s 0)) (ldb (byte 8 24) (rdna-s 1)))
                      (rdna-s 2)))))

(defrdnasem-hand v_dot4_i32_iu8 32 "[AMDMRISA] RDNA 3/4 V_DOT4_I32_IU8: 4x8 dot product + S2 (signed default)"
  (rdna-d (wrap 32 (+ (* (sext 8 (ldb (byte 8 0) (rdna-s 0))) (sext 8 (ldb (byte 8 0) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 8) (rdna-s 0))) (sext 8 (ldb (byte 8 8) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 16) (rdna-s 0))) (sext 8 (ldb (byte 8 16) (rdna-s 1))))
                      (* (sext 8 (ldb (byte 8 24) (rdna-s 0))) (sext 8 (ldb (byte 8 24) (rdna-s 1))))
                      (sext 32 (rdna-s 2))))))

(defrdnasem-hand v_dot8_i32_i4 32 "[RDNA2ISA] 12.13 V_DOT8_I32_I4: signed 8x4 dot product + S2"
  (rdna-d (wrap 32 (+ (* (sext 4 (ldb (byte 4 0) (rdna-s 0))) (sext 4 (ldb (byte 4 0) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 4) (rdna-s 0))) (sext 4 (ldb (byte 4 4) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 8) (rdna-s 0))) (sext 4 (ldb (byte 4 8) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 12) (rdna-s 0))) (sext 4 (ldb (byte 4 12) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 16) (rdna-s 0))) (sext 4 (ldb (byte 4 16) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 20) (rdna-s 0))) (sext 4 (ldb (byte 4 20) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 24) (rdna-s 0))) (sext 4 (ldb (byte 4 24) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 28) (rdna-s 0))) (sext 4 (ldb (byte 4 28) (rdna-s 1))))
                      (sext 32 (rdna-s 2))))))

(defrdnasem-hand v_dot8_u32_u4 32 "[RDNA2ISA] 12.13 V_DOT8_U32_U4: unsigned 8x4 dot product + S2"
  (rdna-d (wrap 32 (+ (* (ldb (byte 4 0) (rdna-s 0)) (ldb (byte 4 0) (rdna-s 1)))
                      (* (ldb (byte 4 4) (rdna-s 0)) (ldb (byte 4 4) (rdna-s 1)))
                      (* (ldb (byte 4 8) (rdna-s 0)) (ldb (byte 4 8) (rdna-s 1)))
                      (* (ldb (byte 4 12) (rdna-s 0)) (ldb (byte 4 12) (rdna-s 1)))
                      (* (ldb (byte 4 16) (rdna-s 0)) (ldb (byte 4 16) (rdna-s 1)))
                      (* (ldb (byte 4 20) (rdna-s 0)) (ldb (byte 4 20) (rdna-s 1)))
                      (* (ldb (byte 4 24) (rdna-s 0)) (ldb (byte 4 24) (rdna-s 1)))
                      (* (ldb (byte 4 28) (rdna-s 0)) (ldb (byte 4 28) (rdna-s 1)))
                      (rdna-s 2)))))

(defrdnasem-hand v_dot8_i32_iu4 32 "[AMDMRISA] RDNA 3/4 V_DOT8_I32_IU4: 8x4 dot product + S2 (signed default)"
  (rdna-d (wrap 32 (+ (* (sext 4 (ldb (byte 4 0) (rdna-s 0))) (sext 4 (ldb (byte 4 0) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 4) (rdna-s 0))) (sext 4 (ldb (byte 4 4) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 8) (rdna-s 0))) (sext 4 (ldb (byte 4 8) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 12) (rdna-s 0))) (sext 4 (ldb (byte 4 12) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 16) (rdna-s 0))) (sext 4 (ldb (byte 4 16) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 20) (rdna-s 0))) (sext 4 (ldb (byte 4 20) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 24) (rdna-s 0))) (sext 4 (ldb (byte 4 24) (rdna-s 1))))
                      (* (sext 4 (ldb (byte 4 28) (rdna-s 0))) (sext 4 (ldb (byte 4 28) (rdna-s 1))))
                      (sext 32 (rdna-s 2))))))

(defrdnasem-hand v_fma_mix_f32 32 "[RDNA2ISA] 12.13 V_FMA_MIX_F32: fused multiply-add (f32 default op_sel)"
  (rdna-d (ffma :f32 :rne (rdna-s 0) (rdna-s 1) (rdna-s 2))))

(defrdnasem-hand v_fma_mixlo_f16 32 "[RDNA2ISA] 12.13 V_FMA_MIXLO_F16: f32 fma converted to low f16 of D"
  (rdna-d (logior (logand (rdna-d) #xFFFF0000)
                  (ldb (byte 16 0) (fcvt :f16 :f32 :rne (ffma :f32 :rne (rdna-s 0) (rdna-s 1) (rdna-s 2)))))))

(defrdnasem-hand v_fma_mixhi_f16 32 "[RDNA2ISA] 12.13 V_FMA_MIXHI_F16: f32 fma converted to high f16 of D"
  (rdna-d (logior (logand (rdna-d) #x0000FFFF)
                  (ash (ldb (byte 16 0) (fcvt :f16 :f32 :rne (ffma :f32 :rne (rdna-s 0) (rdna-s 1) (rdna-s 2)))) 16))))

;; ---- VOPD hand semantics (RDNA 3/4 dual-issue, 100% of VOPD) ----
(defrdnasem-hand v_dual_fmac_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_FMAC_F32: S0 * S1 + D"
  (rdna-d (ffma :f32 :rne (rdna-s 0) (rdna-s 1) (rdna-d))))

(defrdnasem-hand v_dual_fmaak_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_FMAAK_F32: S0 * S1 + K"
  (rdna-d (ffma :f32 :rne (rdna-s 0) (rdna-s 1) (rdna-k))))

(defrdnasem-hand v_dual_fmamk_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_FMAMK_F32: S0 * K + S1"
  (rdna-d (ffma :f32 :rne (rdna-s 0) (rdna-k) (rdna-s 1))))

(defrdnasem-hand v_dual_mul_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_MUL_F32: S0 * S1"
  (rdna-d (fmul :f32 :rne (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_add_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_ADD_F32: S0 + S1"
  (rdna-d (fadd :f32 :rne (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_sub_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_SUB_F32: S0 - S1"
  (rdna-d (fsub :f32 :rne (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_subrev_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_SUBREV_F32: S1 - S0"
  (rdna-d (fsub :f32 :rne (rdna-s 1) (rdna-s 0))))

(defrdnasem-hand v_dual_mul_dx9_zero_f32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_MUL_DX9_ZERO_F32"
  (rdna-d (rdna-mul-dx9 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_mov_b32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_MOV_B32: S0"
  (rdna-d (rdna-s 0)))

(defrdnasem-hand v_dual_cndmask_b32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_CNDMASK_B32: VCC ? S1 : S0"
  (rdna-d (if (/= (rdna-vcc) 0) (rdna-s 1) (rdna-s 0))))

(defrdnasem-hand v_dual_max_f32 32 "[AMDMRISA] RDNA 3 VOPD V_DUAL_MAX_F32: maxNum(S0, S1)"
  (rdna-d (fmaxnum :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_min_f32 32 "[AMDMRISA] RDNA 3 VOPD V_DUAL_MIN_F32: minNum(S0, S1)"
  (rdna-d (fminnum :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_max_num_f32 32 "[AMDMRISA] RDNA 4 VOPD V_DUAL_MAX_NUM_F32: maxNum(S0, S1)"
  (rdna-d (fmaxnum :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_min_num_f32 32 "[AMDMRISA] RDNA 4 VOPD V_DUAL_MIN_NUM_F32: minNum(S0, S1)"
  (rdna-d (fminnum :f32 (rdna-s 0) (rdna-s 1))))

(defrdnasem-hand v_dual_dot2acc_f32_f16 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_DOT2ACC_F32_F16"
  (rdna-d (fadd :f32 :rne
                (fadd :f32 :rne
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 0) (rdna-s 1))))
                      (fmul :f32 :rne (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 0)))
                            (fcvt :f32 :f16 :rne (ldb (byte 16 16) (rdna-s 1)))))
                (rdna-d))))

(defrdnasem-hand v_dual_dot2acc_f32_bf16 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_DOT2ACC_F32_BF16"
  (rdna-d (fadd :f32 :rne
                (fadd :f32 :rne
                      (fmul :f32 :rne (rdna-bf16-to-f32 (rdna-s 0)) (rdna-bf16-to-f32 (rdna-s 1)))
                      (fmul :f32 :rne (rdna-bf16-to-f32 (ash (rdna-s 0) -16))
                            (rdna-bf16-to-f32 (ash (rdna-s 1) -16))))
                (rdna-d))))

(defrdnasem-hand v_dual_add_nc_u32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_ADD_NC_U32: wrap32(S0 + S1)"
  (rdna-d (wrap 32 (+ (rdna-s 0) (rdna-s 1)))))

(defrdnasem-hand v_dual_lshlrev_b32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_LSHLREV_B32: S1 << S0[4:0]"
  (rdna-d (wrap 32 (ash (rdna-s 1) (ldb (byte 5 0) (rdna-s 0))))))

(defrdnasem-hand v_dual_and_b32 32 "[AMDMRISA] RDNA 3/4 VOPD V_DUAL_AND_B32: S0 & S1"
  (rdna-d (logand (rdna-s 0) (rdna-s 1))))

;;; ---- the integer VALU view (the ROCm host's tiles, src/isel/rdna.lisp; rdna_sem_gpu) -------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rdna-int-tile-ops*
    '("WRAP" "SEXT" "LDB" "BYTE" "ASH" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "+" "-" "*"
      "IF" "LET" "LET*" "B2I" "=" "/=" "<" ">" "<=" ">=" "RDNA-S" "RDNA-VCC")
    "the 32-bit integer VALU tile vocabulary (costgen.c's known[] + comparisons): opcodes whose D body uses
     only these operators enter RDNA-INT-VALU")

  (defun rdna-forms-named (form test)
    "the subforms of FORM whose car is a symbol whose name TEST accepts, each once (not looked into)"
    (let ((out nil))
      (labels ((walk (x)
                 (when (consp x)
                   (if (and (symbolp (car x)) (funcall test (symbol-name (car x))))
                       (pushnew x out :test #'equal)
                       (mapc #'walk x)))))
        (walk form))
      out))

  (defun rdna-int-tile-body-p (form)
    "t when every operator head in FORM is in *RDNA-INT-TILE-OPS* (skipping LET/LET* binding names)"
    (cond ((atom form) t)
          ((not (symbolp (car form))) nil)
          ((member (symbol-name (car form)) '("LET" "LET*") :test #'string=)
           (and (every (lambda (b) (and (consp b) (= (length b) 2) (rdna-int-tile-body-p (second b))))
                       (second form))
                (every #'rdna-int-tile-body-p (cddr form))))
          (t (and (member (symbol-name (car form)) *rdna-int-tile-ops* :test #'string=)
                  (every #'rdna-int-tile-body-p (cdr form))))))

  (defun rdna-int-valu (s)
    "S (an RDNA-SEM) as a 32-bit integer VALU operation of one lane -> its value form, the number of sources it
     reads (S0 ... S(n-1)), whether it is a compare (D: the lane's bit of a mask), whether it reads VCC; nil when
     S is not one: a scalar or non-32-bit opcode, an opcode absent from the model's VOP1/2/C/3A encodings, a body
     that writes more than D or reads D/SCC/immediate, or uses operators outside *RDNA-INT-TILE-OPS*"
    (let* ((name (string-downcase (string (rdnas-name s))))
           (body (rdnas-body s))
           (enc (assoc name (rdna-encodings) :test #'string-equal)))
      (when (and (= (rdnas-width s) 32) (eql (search "v_" name) 0)
                 enc (member (second enc) '(vop1 vop2 vopc vop3a) :test #'string-equal)
                 (= (length body) 1) (consp (first body)) (eq (car (first body)) 'rdna-d)
                 (= (length (first body)) 2)
                 (rdna-int-tile-body-p (second (first body))))
        (let* ((value (second (first body)))
               (reads (rdna-forms-named value (lambda (n) (eql (search "RDNA-" n) 0)))))
          (when (every (lambda (r) (or (and (eq (car r) 'rdna-s) (integerp (second r)) (<= 0 (second r) 2))
                                       (equal r '(rdna-vcc))))
                       reads)
            (values value
                    (1+ (reduce #'max (mapcar (lambda (r) (if (eq (car r) 'rdna-s) (second r) -1)) reads)
                                :initial-value -1))
                    (eql (search "v_cmp_" name) 0)
                    (and (member '(rdna-vcc) reads :test #'equal) t)))))))

  (defparameter *rdna-float-valu-names*
    '("v_add_f32" "v_sub_f32" "v_subrev_f32" "v_mul_f32" "v_fma_f32"
      "v_floor_f32" "v_trunc_f32" "v_rcp_f32" "v_rsq_f32" "v_sqrt_f32"
      "v_exp_f32" "v_log_f32" "v_sin_f32" "v_cos_f32"
      "v_cmp_lt_f32" "v_cmp_eq_f32" "v_cmp_le_f32" "v_cmp_gt_f32"
      "v_cmp_lg_f32" "v_cmp_ge_f32" "v_cmp_neq_f32" "v_cmp_nlt_f32"
      "v_cmp_nle_f32" "v_cmp_ngt_f32" "v_cmp_nge_f32" "v_cmp_nlg_f32"
      "v_cndmask_b32" "v_and_b32" "v_xor_b32")
    "32-bit RDNA 2 VALU opcodes exposed to the float lane view (src/isel/rdna.lisp :rdna-float)")

  (defun rdna-normalize-float (form)
    "map gcngen's RDNA-EXP2 / RDNA-LOG2 forms to core's FEXP2 / FLOG2"
    (cond ((atom form) form)
          ((eq (car form) 'rdna-exp2) `(fexp2 :f32 ,(rdna-normalize-float (second form))))
          ((eq (car form) 'rdna-log2) `(flog2 :f32 ,(rdna-normalize-float (second form))))
          (t (mapcar #'rdna-normalize-float form))))

  (defun rdna-float-valu (s)
    "S (an RDNA-SEM) as a 32-bit float VALU lane operation -> value, nargs, cmp-p, vcc-p; or nil"
    (let ((name (string-downcase (string (rdnas-name s)))) (body (rdnas-body s)))
      (when (and (= (rdnas-width s) 32)
                 (member name *rdna-float-valu-names* :test #'string=)
                 (= (length body) 1) (consp (first body)) (eq (car (first body)) 'rdna-d)
                 (= (length (first body)) 2))
        (let* ((value (rdna-normalize-float (second (first body))))
               (reads (rdna-forms-named value (lambda (n) (eql (search "RDNA-" n) 0)))))
          (when (every (lambda (r) (or (and (eq (car r) 'rdna-s) (integerp (second r)) (<= 0 (second r) 2))
                                       (equal r '(rdna-vcc))))
                       reads)
            (values value
                    (1+ (reduce #'max (mapcar (lambda (r) (if (eq (car r) 'rdna-s) (second r) -1)) reads)
                                :initial-value -1))
                    (eql (search "v_cmp_" name) 0)
                    (and (member '(rdna-vcc) reads :test #'equal) t))))))))
