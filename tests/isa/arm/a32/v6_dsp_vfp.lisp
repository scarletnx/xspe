;;;; v6_dsp_vfp.lisp - ARM11 (VFPv2-D16 + ARMv6 DSP) semantics and Q-flag/edge tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a32)

(defvar *v6-fails* 0)
(defvar *v6-cpu* (make-arm))
(defconstant +v6-pc+ #x1000)

(defun v6-check (label got expected)
  (unless (= got expected)
    (format t "FAIL ~A: got #x~X, want #x~X~%" label got expected)
    (incf *v6-fails*)))

(defun v6-enc (name &rest given)
  (let* ((sym (intern (symbol-name name) :isa.a32))
         (insn (or (find sym (isa-insns (find-isa 'a32)) :key #'insn-name)
                   (error "v6_dsp_vfp: no instruction ~S" name))))
    (apply #'isa-encode 'a32 sym
           (loop for (f nil nil) in (insn-fields insn)
                 for k = (intern (symbol-name f) :keyword)
                 append (list k (or (getf given k) (if (string= (symbol-name f) "COND") 14 0)))))))

(defun v6-run (word)
  (setf (arm-exc *v6-cpu*) 0 (arm-pc *v6-cpu*) +v6-pc+)
  (mem-write 32 +v6-pc+ word :le)
  (arm-step *v6-cpu*))

(defun v6-reset (&optional (cpsr #x10))
  (arm-reset *v6-cpu*)
  (setf (arm-cpsr *v6-cpu*) cpsr (arm-fpscr *v6-cpu*) 0 (arm-exc *v6-cpu*) 0)
  (dotimes (i 15) (setf (aref (arm-r *v6-cpu*) i) 0))
  (dotimes (i 16) (setf (aref (arm-d *v6-cpu*) i) 0)))

(defun v6-q () (ldb (byte 1 27) (arm-cpsr *v6-cpu*)))
(defun v6-r (n) (aref (arm-r *v6-cpu*) n))
(defun v6-set-r (n v) (setf (aref (arm-r *v6-cpu*) n) v))
(defun v6-d (n) (aref (arm-d *v6-cpu*) n))
(defun v6-set-d (n v) (setf (aref (arm-d *v6-cpu*) n) v))
(defun v6-s (n) (ldb (byte 32 (* 32 (logand n 1))) (aref (arm-d *v6-cpu*) (ash n -1))))
(defun v6-set-s (n v)
  (setf (aref (arm-d *v6-cpu*) (ash n -1))
        (dpb v (byte 32 (* 32 (logand n 1))) (aref (arm-d *v6-cpu*) (ash n -1)))))

;;; ---- DSP: SSAT, USAT, SSAT16, USAT16, QDADD, QDSUB, USAD8, USADA8 (including sticky Q) ----
(v6-reset)
;; SSAT r0, #8, r1 (sat-imm=7): non-saturating keeps Q=0, saturating sets Q=1, sticky stays 1
(v6-set-r 1 100)
(v6-run (v6-enc 'ssat-a1 :rd 0 :rn 1 :sat-imm 7 :imm5 0 :sh 0))
(v6-check "ssat in-range val" (v6-r 0) 100)
(v6-check "ssat in-range Q=0" (v6-q) 0)

(v6-set-r 1 300)
(v6-run (v6-enc 'ssat-a1 :rd 0 :rn 1 :sat-imm 7 :imm5 0 :sh 0))
(v6-check "ssat hi-sat val" (v6-r 0) 127)
(v6-check "ssat hi-sat Q=1" (v6-q) 1)

(v6-set-r 1 50)
(v6-run (v6-enc 'ssat-a1 :rd 0 :rn 1 :sat-imm 7 :imm5 0 :sh 0))
(v6-check "ssat sticky Q stays 1" (v6-q) 1)

;; SSAT with ASR #32 (sh=1, imm5=0): negative -> -1, non-negative -> 0
(v6-reset)
(v6-set-r 1 #x80000000)
(v6-run (v6-enc 'ssat-a1 :rd 0 :rn 1 :sat-imm 7 :imm5 0 :sh 1))
(v6-check "ssat asr#32 neg" (v6-r 0) #xFFFFFFFF)
(v6-check "ssat asr#32 Q=0" (v6-q) 0)

;; USAT r0, #8, r1 (sat-imm=8)
(v6-reset)
(v6-set-r 1 #xFFFFFFFB) ; -5
(v6-run (v6-enc 'usat-a1 :rd 0 :rn 1 :sat-imm 8 :imm5 0 :sh 0))
(v6-check "usat neg->0" (v6-r 0) 0)
(v6-check "usat neg Q=1" (v6-q) 1)

(v6-reset)
(v6-set-r 1 300)
(v6-run (v6-enc 'usat-a1 :rd 0 :rn 1 :sat-imm 8 :imm5 1 :sh 0)) ; LSL #1 -> 600 -> 255
(v6-check "usat lsl#1 hi" (v6-r 0) 255)
(v6-check "usat lsl#1 Q=1" (v6-q) 1)

;; SSAT16 r0, #8, r1 (sat-imm=7)
(v6-reset)
(v6-set-r 1 #xFF00012C) ; hi=-256, lo=300
(v6-run (v6-enc 'ssat16-a1 :rd 0 :rn 1 :sat-imm 7))
(v6-check "ssat16 clamp" (v6-r 0) #xFF80007F)
(v6-check "ssat16 Q=1" (v6-q) 1)

(v6-reset)
(v6-set-r 1 #xFFE00020) ; hi=-32, lo=32
(v6-run (v6-enc 'ssat16-a1 :rd 0 :rn 1 :sat-imm 7))
(v6-check "ssat16 no-clamp" (v6-r 0) #xFFE00020)
(v6-check "ssat16 Q=0" (v6-q) 0)

;; USAT16 r0, #8, r1 (sat-imm=8)
(v6-reset)
(v6-set-r 1 #xFFFB0190) ; hi=-5, lo=400
(v6-run (v6-enc 'usat16-a1 :rd 0 :rn 1 :sat-imm 8))
(v6-check "usat16 clamp" (v6-r 0) #x000000FF)
(v6-check "usat16 Q=1" (v6-q) 1)

;; QDADD: saturates 2*Rn (sets Q) even if Rm + sat(2*Rn) does not overflow
(v6-reset)
(v6-set-r 1 #x50000000) ; 2*Rn overflows -> 0x7FFFFFFF, Q=1
(v6-set-r 2 #x80000000) ; -2^31 + 0x7FFFFFFF = -1 (no outer sat!)
(v6-run (v6-enc 'qdadd-a1 :rd 0 :rm 2 :rn 1))
(v6-check "qdadd inner-sat val" (v6-r 0) #xFFFFFFFF)
(v6-check "qdadd inner-sat Q=1" (v6-q) 1)

;; QDSUB: Rm - sat(2*Rn), INT32_MIN - (-2) vs INT32_MAX - (-sat)
(v6-reset)
(v6-set-r 1 #x40000000) ; 2*Rn = 0x80000000 -> sat 0x7FFFFFFF, Q=1
(v6-set-r 2 #x80000000) ; -2^31 - 0x7FFFFFFF -> sat 0x80000000
(v6-run (v6-enc 'qdsub-a1 :rd 0 :rm 2 :rn 1))
(v6-check "qdsub sat val" (v6-r 0) #x80000000)
(v6-check "qdsub sat Q=1" (v6-q) 1)

(v6-reset)
(v6-set-r 1 10)
(v6-set-r 2 50)
(v6-run (v6-enc 'qdsub-a1 :rd 0 :rm 2 :rn 1))
(v6-check "qdsub no-sat val" (v6-r 0) 30)
(v6-check "qdsub no-sat Q=0" (v6-q) 0)

;; USAD8 and USADA8
(v6-reset)
(v6-set-r 1 #x01FF1020)
(v6-set-r 2 #x04002010)
(v6-set-r 3 1000)
;; |1-4| + |255-0| + |16-32| + |32-16| = 3 + 255 + 16 + 16 = 290
(v6-run (v6-enc 'usad8-a1 :rd 0 :rn 1 :rm 2))
(v6-check "usad8" (v6-r 0) 290)
(v6-run (v6-enc 'usada8-a1 :rd 0 :rn 1 :rm 2 :ra 3))
(v6-check "usada8" (v6-r 0) 1290)

;;; ---- VFP: the 12 CTR VFP ops + edge cases (NaN, Inf, +-0, overflow) ----
(v6-reset)
(v6-set-s 1 #x3FC00000) (v6-set-s 2 #x40100000) ; 1.5, 2.25
(v6-run (v6-enc 'vadd-f-a2 :size 2 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0))
(v6-check "vadd.f32" (v6-s 0) #x40700000)
(v6-run (v6-enc 'vsub-f-a2 :size 2 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0))
(v6-check "vsub.f32" (v6-s 0) #xBF400000)
(v6-run (v6-enc 'vmul-f-a2 :size 2 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0))
(v6-check "vmul.f32" (v6-s 0) #x40580000)
(v6-run (v6-enc 'vdiv-a1 :size 2 :vd 0 :d 0 :vn 1 :n 0 :vm 0 :m 1)) ; s2/s1 = 2.25/1.5 = 1.5
(v6-check "vdiv.f32" (v6-s 0) #x3FC00000)

;; NaN propagation + Inf/0
(v6-set-s 1 #x7F800000) (v6-set-s 2 #x00000000) ; +inf * +0 -> QNaN
(v6-run (v6-enc 'vmul-f-a2 :size 2 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0))
(v6-check "vmul.f32 inf*0" (v6-s 0) #x7FC00000)
(v6-set-s 1 #x3F800000) (v6-set-s 2 #x80000000) ; 1.0 / -0.0 -> -inf
(v6-run (v6-enc 'vdiv-a1 :size 2 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0))
(v6-check "vdiv.f32 1/-0" (v6-s 0) #xFF800000)

;; VMLA, VNMLA, VNMUL, VSQRT, VCMP
(v6-set-s 0 #x3F800000) (v6-set-s 1 #x40000000) (v6-set-s 2 #x40400000) ; 1 + 2*3 = 7
(v6-run (v6-enc 'vmla-f-a2 :size 2 :op 0 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0))
(v6-check "vmla.f32" (v6-s 0) #x40E00000)
(v6-set-s 0 #x3F800000)
(v6-run (v6-enc 'vnmla-a1 :size 2 :op 1 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0)) ; -1 - 6 = -7
(v6-check "vnmla.f32" (v6-s 0) #xC0E00000)
(v6-run (v6-enc 'vnmla-a2 :size 2 :op 1 :vd 0 :d 0 :vn 0 :n 1 :vm 1 :m 0)) ; -(2*3) = -6
(v6-check "vnmul.f32" (v6-s 0) #xC0C00000)
(v6-set-s 1 #x41100000) ; 9.0 -> sqrt = 3.0
(v6-run (v6-enc 'vsqrt-a1 :size 2 :vd 0 :d 0 :vm 0 :m 1))
(v6-check "vsqrt.f32" (v6-s 0) #x40400000)
(v6-set-s 0 #x7FC00001) (v6-set-s 1 #x3F800000) ; QNaN vs 1.0 -> unordered (0011)
(v6-run (v6-enc 'vcmp-a1 :size 2 :e 0 :vd 0 :d 0 :vm 0 :m 1))
(v6-check "vcmp.f32 NaN nzcv" (ldb (byte 4 28) (arm-fpscr *v6-cpu*)) #b0011)
(v6-set-s 0 #x80000000) ; -0.0 vs +0.0 -> equal (0110)
(v6-run (v6-enc 'vcmp-a2 :size 2 :e 0 :vd 0 :d 0))
(v6-check "vcmp.f32 -0 vs 0" (ldb (byte 4 28) (arm-fpscr *v6-cpu*)) #b0110)

;; VCVT f32 <-> f64 and int <-> f32
(v6-set-s 1 #x3FC00000) ; 1.5f -> 1.5d (#x3FF8000000000000)
(v6-run (v6-enc 'vcvt-ds-a1 :vd 2 :d 0 :vm 0 :m 1))
(v6-check "vcvt.f64.f32" (v6-d 2) #x3FF8000000000000)
(v6-run (logior #x100 (v6-enc 'vcvt-ds-a1 :vd 0 :d 0 :vm 2 :m 0))) ; 1.5d -> 1.5f
(v6-check "vcvt.f32.f64" (v6-s 0) #x3FC00000)
(v6-set-s 1 #xFFFFFFFB) ; -5 (signed) -> -5.0f (#xC0A00000)
(v6-run (v6-enc 'vcvt-iv-a1 :size 2 :opc2 0 :op 1 :vd 0 :d 0 :vm 0 :m 1))
(v6-check "vcvt.f32.s32" (v6-s 0) #xC0A00000)
(v6-set-s 1 #xC0A00000) ; -5.0f -> -5
(v6-run (v6-enc 'vcvt-iv-a1 :size 2 :opc2 5 :op 1 :vd 0 :d 0 :vm 0 :m 1))
(v6-check "vcvt.s32.f32" (v6-s 0) #xFFFFFFFB)

(if (= *v6-fails* 0)
    (format t "a32_v6_dsp_vfp: PASS~%")
    (error "a32_v6_dsp_vfp: FAIL (~D failures)" *v6-fails*))
