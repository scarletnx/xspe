;;;; execlow.lisp - lower the R700 shader executor to C99 and verify bit-for-bit Lisp == C99 execution.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.r700)

(defvar *r700-low-st* (make-r700))
(declaim (type r700 *r700-low-st*))

(defun say-kv (label v)
  (declare (type u32 v))
  (host-write-string label)
  (host-write-hex v 8)
  (host-newline)
  nil)

(define-entry main "main" ()
  (let ((st *r700-low-st*) (wrong 0))
    (declare (type r700 st) (type u32 wrong))
    ;; 1. VLIW5 ALU + modifiers + literals + PV/PS + MULADD + integer/shift/mul + transcendentals
    (r700-reset st)
    (r700-gpr-set4 st 0 #x40000000 #x40400000 10 3) ; 2.0, 3.0, 10i, 3i
    (r700-put-cf-alu st 0 2 5) ; 6 slots: q2..q7
    (r700-put-cf st 1 0 'cf_inst_nop :end-of-program 1)
    ;; Group 0: X=MULADD(2,3,lit.x=5)=11, Y=SUB_INT(10,3)=7, T=MULLO_INT(10,3)=30 (Trans!)
    (r700-put-alu-op3 st 2 'op3_inst_muladd 1 0 0 0 0 1 +r700-src-literal+ 0 :last 0)
    (r700-put-alu-op2 st 3 'op2_inst_sub_int 1 1 0 2 :src1-sel 0 :src1-chan 3 :last 0)
    (r700-put-alu-op2 st 4 'op2_inst_mullo_int 1 2 0 2 :src1-sel 0 :src1-chan 3 :last 1)
    (r700-prog-put64 st 5 #x40A00000 0) ; lit.x = 5.0f
    ;; Group 1: X=ADD(PV.x, 1.0)=12.0, Y=ADD_INT(PV.y, PS)=37
    (r700-put-alu-op2 st 6 'op2_inst_add 2 0 +r700-src-pv+ 0 :src1-sel +r700-src-1+ :src1-chan 0 :last 0)
    (r700-put-alu-op2 st 7 'op2_inst_add_int 2 1 +r700-src-pv+ 1 :src1-sel +r700-src-ps+ :src1-chan 0 :last 1)
    (let ((s1 (r700-run st 64)))
      (declare (type u8 s1))
      (when (/= s1 +r700-status-ended+) (setq wrong (+ wrong 1)))
      (when (/= (r700-gpr-get st 2 0) #x41400000) (setq wrong (+ wrong 1))) ; 12.0f
      (when (/= (r700-gpr-get st 2 1) 37) (setq wrong (+ wrong 1))))

    ;; 1b. Structured if/else (ALU_PUSH_BEFORE / JUMP / ELSE / POP) + SQRT_IEEE + RECIP_IEEE
    (r700-reset st)
    (r700-gpr-set st 0 0 #xBF800000) ; -1.0f -> takes ELSE branch!
    (r700-put-cf-alu st 0 8 0 :cf-inst 'cf_inst_alu_push_before)
    (r700-put-cf st 1 3 'cf_inst_jump)
    (r700-put-cf-alu st 2 9 0)
    (r700-put-cf st 3 5 'cf_inst_else)
    (r700-put-cf-alu st 4 10 2)
    (r700-put-cf st 5 0 'cf_inst_pop :pop-count 1 :end-of-program 1)
    (r700-put-alu-op2 st 8 'op2_inst_pred_setgt 0 0 0 0 :src1-sel +r700-src-0+ :src1-chan 0
                      :update-exec 1 :write-mask 0 :last 1)
    (r700-put-alu-op2 st 9 'op2_inst_mov 1 0 +r700-src-1+ 0 :last 1)
    ;; Else branch: R1.x = RECIP_IEEE(SQRT_IEEE(16.0)) = 0.25f (#x3E800000)
    (r700-put-alu-op2 st 10 'op2_inst_sqrt_ieee 1 0 +r700-src-literal+ 0 :last 1)
    (r700-prog-put64 st 11 #x41800000 0) ; 16.0f
    (r700-put-alu-op2 st 12 'op2_inst_recip_ieee 1 0 +r700-src-ps+ 0 :last 1)
    (let ((s1b (r700-run st 64)))
      (declare (type u8 s1b))
      (when (/= s1b +r700-status-ended+) (setq wrong (+ wrong 1)))
      (when (/= (r700-gpr-get st 1 0) #x3E800000) (setq wrong (+ wrong 1)))
      (when (/= (r700-sp st) 0) (setq wrong (+ wrong 1))))

    ;; 2. CF branch (if/else) + DX9 loop + CALL/RETURN
    (r700-reset st)
    (r700-cfile-set st 0 0 #x3F800000) ; 1.0
    (r700-cfile-set st 1 0 #x40000000) ; 2.0
    (r700-cfile-set st 2 0 #x40400000) ; 3.0
    (r700-cfile-set st 3 0 #x40800000) ; 4.0
    (r700-set-loop-const st 0 4 0 1)
    ;; CF0: LOOP_START cf_const=0 -> skip to CF3
    (r700-put-cf st 0 3 'cf_inst_loop_start :cf-const 0)
    ;; CF1: CALL -> CF5 (accumulates C[aL].x into R0.x)
    (r700-put-cf st 1 5 'cf_inst_call :call-count 1)
    ;; CF2: LOOP_END -> CF1
    (r700-put-cf st 2 1 'cf_inst_loop_end)
    ;; CF3: EXPORT_DONE MRT0 from R0, EOP=1
    (r700-put-export st 3 0 0 0 :cf-inst 'cf_inst_export_done :end-of-program 1)
    ;; CF5: ALU @ q8 (R0.x += C[aL].x), CF6: RETURN
    (r700-put-cf-alu st 5 8 0)
    (r700-put-cf st 6 0 'cf_inst_return)
    (r700-put-alu-op2 st 8 'op2_inst_add 0 0 0 0 :src1-sel +r700-src-cfile-base+ :src1-chan 0
                      :src1-rel 1 :index-mode 4 :last 1)
    (let ((s2 (r700-run st 128)))
      (declare (type u8 s2))
      (when (/= s2 +r700-status-ended+) (setq wrong (+ wrong 1)))
      (when (/= (r700-exp-pix-get st 0 0) #x41200000) (setq wrong (+ wrong 1))) ; 10.0f
      (when (/= (r700-sp st) 0) (setq wrong (+ wrong 1))))

    ;; 3. VS (VTX fetch + DOT4 + EXPORT POS0/PARAM0) -> PS (TEX_INST_SAMPLE + KC0 + CLAMP + MRT0)
    (r700-reset st)
    (setf (r700-stage st) +r700-stage-vs+)
    (r700-vbuf-set st 0 0 32 16 35 0 0)
    (r700-mem-write32 st 0 #x3F800000)  ; 1.0
    (r700-mem-write32 st 4 #x40000000)  ; 2.0
    (r700-mem-write32 st 8 #x40400000)  ; 3.0
    (r700-mem-write32 st 12 #x3F800000) ; 1.0
    (r700-cfile-set4 st 0 #x40000000 0 0 #x41200000) ; (2, 0, 0, 10) -> 1*2+10 = 12.0
    (r700-put-cf st 0 4 'cf_inst_vtx :count 0)
    (r700-put-cf-alu st 1 6 3)
    (r700-put-export st 2 60 1 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
    (r700-put-vtx-fetch st 4 0 0 1 35 :offset 0)
    (dotimes (k 4)
      (r700-put-alu-op2 st (+ 6 k) 'op2_inst_dot4 2 0 1 k
                        :src1-sel +r700-src-cfile-base+ :src1-chan k
                        :write-mask (if (= k 0) 1 0) :last (if (= k 3) 1 0)))
    (let ((s3 (r700-run st 64))
          (pos-x (r700-exp-pos-get st 0 0)))
      (declare (type u8 s3) (type u32 pos-x))
      (when (/= s3 +r700-status-ended+) (setq wrong (+ wrong 1)))
      (when (/= pos-x #x41400000) (setq wrong (+ wrong 1)))
      (say-kv "vs_pos_x " pos-x))

    ;; 4. PS texture sample + KCache multiply + clamp
    (r700-reset st)
    (setf (r700-stage st) +r700-stage-ps+)
    (r700-gpr-set4 st 0 #x3F400000 #x3E800000 0 0) ; (0.75, 0.25)
    (r700-tex-set st 0 256 2 2 1 1)
    (r700-mem-write32 st 272 #x3F000000) ; 0.5
    (r700-mem-write32 st 276 #x3F400000) ; 0.75
    (r700-mem-write32 st 280 #x3E800000) ; 0.25
    (r700-mem-write32 st 284 #x3F800000) ; 1.0
    (r700-kcache-set4 st 0 0 #x40000000 #x40000000 #x40000000 #x3F800000)
    (r700-put-cf st 0 4 'cf_inst_tex :count 0)
    (r700-put-cf-alu st 1 6 3 :kcache-bank0 0 :kcache-mode0 1 :kcache-addr0 0)
    (r700-put-export st 2 0 0 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
    (r700-put-tex st 4 'tex_inst_sample 0 0 1)
    (dotimes (c 4)
      (r700-put-alu-op2 st (+ 6 c) 'op2_inst_mul 1 c 1 c
                        :src1-sel +r700-src-kc0-base+ :src1-chan c :clamp 1 :last (if (= c 3) 1 0)))
    (let ((s4 (r700-run st 64))
          (mr (r700-exp-pix-get st 0 0))
          (mg (r700-exp-pix-get st 0 1))
          (mb (r700-exp-pix-get st 0 2)))
      (declare (type u8 s4) (type u32 mr mg mb))
      (when (/= s4 +r700-status-ended+) (setq wrong (+ wrong 1)))
      (when (/= mr #x3F800000) (setq wrong (+ wrong 1)))
      (when (/= mg #x3F800000) (setq wrong (+ wrong 1)))
      (when (/= mb #x3F000000) (setq wrong (+ wrong 1)))
      (say-kv "ps_mrt0_b " mb))

    ;; 5. 64-bit FP (ADD_64, MULADD_64, FREXP_64, LDEXP_64, FLT64_TO_FLT32, PRED_SETGT_64) & TEX queries
    (r700-reset st)
    (r700-gpr-set4 st 0 #x40080000 #x00000000 #x40180000 #x00000000) ; 3.0, 6.0
    (r700-gpr-set4 st 1 #x40280000 #x00000000 0 0)                   ; 12.0
    (r700-tex-set st 0 0 16 8 1 4)
    (r700-tex-samples-set st 0 4)
    (r700-put-cf-alu st 0 4 7) ; 8 slots: q4..q11 (MULADD_64 + FLT64_TO_FLT32 + PRED_SETGT_64)
    (r700-put-cf st 1 12 'cf_inst_tex :count 0) ; GET_NUMBER_OF_SAMPLES
    (r700-put-cf st 2 0 'cf_inst_nop :end-of-program 1)
    ;; Group 0: MULADD_64(3.0, 6.0, 12.0) -> R2.xy = (0, 0x403E0000) = 30.0
    (r700-put-alu-op3 st 4 'op3_inst_muladd_64 2 0 0 0 0 2 1 0 :last 0)
    (r700-put-alu-op3 st 5 'op3_inst_muladd_64 2 1 0 0 0 2 1 0 :last 0)
    (r700-put-alu-op3 st 6 'op3_inst_muladd_64 2 2 0 0 0 2 1 0 :last 0)
    (r700-put-alu-op3 st 7 'op3_inst_muladd_64 2 3 0 1 0 3 1 1 :last 1)
    ;; Group 1: FLT64_TO_FLT32(R2.yx) -> R3.x (30.0f = #x41F00000) + PRED_SETGT_64(6.0, 3.0) -> R3.zw (0, 0)
    (r700-put-alu-op2 st 8 'op2_inst_flt64_to_flt32 3 0 2 1 :last 0)
    (r700-put-alu-op2 st 9 'op2_inst_flt64_to_flt32 3 1 2 0 :last 0)
    (r700-put-alu-op2 st 10 'op2_inst_pred_setgt_64 3 2 0 2 :src1-sel 0 :src1-chan 0 :last 0)
    (r700-put-alu-op2 st 11 'op2_inst_pred_setgt_64 3 3 0 3 :src1-sel 0 :src1-chan 1 :last 1)
    (r700-put-tex st 12 'tex_inst_get_number_of_samples 0 0 4)
    (let ((s5a (r700-run st 64)))
      (declare (type u8 s5a))
      (when (/= s5a +r700-status-ended+) (setq wrong (+ wrong 1)))
      (when (/= (r700-gpr-get st 2 1) #x403E0000) (setq wrong (+ wrong 1)))
      (when (/= (r700-gpr-get st 3 0) #x41F00000) (setq wrong (+ wrong 1)))
      (when (/= (r700-gpr-get st 3 2) 0) (setq wrong (+ wrong 1)))
      (when (/= (r700-gpr-get st 4 3) 4) (setq wrong (+ wrong 1))))

    ;; 6. Refusal on undescribed OP3 opcode (31)
    (r700-reset st)
    (r700-put-cf-alu st 0 2 0)
    (r700-put-cf st 1 0 'cf_inst_nop :end-of-program 1)
    (r700-put-alu-op3 st 2 31 0 0 0 0 0 0 0 0 :last 1)
    (let ((s5 (r700-run st 64)))
      (declare (type u8 s5))
      (when (/= s5 +r700-status-refused+) (setq wrong (+ wrong 1)))
      (host-write-string "refuse_status ") (host-write-dec s5)
      (host-write-string " wrong ") (host-write-dec wrong)
      (host-newline)))
  0)
