;;;; exec.lisp - unit tests for R700 CF control flow, loops, subroutines, VTX/TEX/MEM/LDS, exports, VS->PS.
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

(defparameter *st* (make-r700))

;;; ---- 1. Structured if / else / endif via ALU_PUSH_BEFORE, JUMP, ELSE, POP -----------------------

(defun run-branch-test (cond-val)
  (r700-reset *st*)
  (r700-gpr-set *st* 0 0 cond-val)
  ;; CF0: ALU_PUSH_BEFORE @ q8 (1 slot): PRED_SETGT(R0.x, 0.0) UPDATE_EXEC=1
  (r700-put-cf-alu *st* 0 8 0 :cf-inst 'cf_inst_alu_push_before)
  ;; CF1: JUMP -> CF3 (ELSE) if inactive
  (r700-put-cf *st* 1 3 'cf_inst_jump)
  ;; CF2: ALU @ q9 (1 slot): R1.x = 1.0 (then-branch)
  (r700-put-cf-alu *st* 2 9 0)
  ;; CF3: ELSE -> CF5 (POP)
  (r700-put-cf *st* 3 5 'cf_inst_else)
  ;; CF4: ALU @ q10 (1 slot): R1.x = 0.5 (else-branch)
  (r700-put-cf-alu *st* 4 10 0)
  ;; CF5: POP 1, END_OF_PROGRAM
  (r700-put-cf *st* 5 0 'cf_inst_pop :pop-count 1 :end-of-program 1)
  ;; ALU clauses
  (r700-put-alu-op2 *st* 8 'op2_inst_pred_setgt 0 0 0 0 :src1-sel +r700-src-0+ :src1-chan 0
                    :update-exec 1 :write-mask 0 :last 1)
  (r700-put-alu-op2 *st* 9 'op2_inst_mov 1 0 +r700-src-1+ 0 :last 1)
  (r700-put-alu-op2 *st* 10 'op2_inst_mov 1 0 +r700-src-0-5+ 0 :last 1)
  (check-eq "branch status ended" (r700-run *st* 64) +r700-status-ended+)
  (check-eq "branch stack balanced" (r700-sp *st*) 0)
  (r700-gpr-get *st* 1 0))

(check-eq "if/else true branch -> 1.0" (run-branch-test (fconst :f32 5.0)) (fconst :f32 1.0))
(check-eq "if/else false branch -> 0.5" (run-branch-test (fconst :f32 -2.0)) (fconst :f32 0.5))

;;; ---- 2. ALU_ELSE_AFTER and ALU_POP_AFTER --------------------------------------------------------

(r700-reset *st*)
(r700-gpr-set *st* 0 0 (fconst :f32 2.0))
;; CF0: ALU_ELSE_AFTER @ q4 (1 slot): PRED_SETGT(R0.x, 0.0) -> true, then ELSE_AFTER inverts -> inactive
(r700-put-cf-alu *st* 0 4 0 :cf-inst 'cf_inst_alu_else_after)
;; CF1: ALU_POP_AFTER @ q5 (1 slot): R1.x = 1.0 (skipped because inactive!), then pops stack -> active
(r700-put-cf-alu *st* 1 5 0 :cf-inst 'cf_inst_alu_pop_after)
;; CF2: ALU @ q6 (1 slot): R2.x = 0.5 (runs because active restored!)
(r700-put-cf-alu *st* 2 6 0)
;; CF3: END_PROGRAM (Mesa/Latte CF_INST 25)
(r700-prog-put64 *st* 3 0 (ash 25 23))
(r700-put-alu-op2 *st* 4 'op2_inst_pred_setgt 0 0 0 0 :src1-sel +r700-src-0+ :src1-chan 0
                  :update-exec 1 :write-mask 0 :last 1)
(r700-put-alu-op2 *st* 5 'op2_inst_mov 1 0 +r700-src-1+ 0 :last 1)
(r700-put-alu-op2 *st* 6 'op2_inst_mov 2 0 +r700-src-0-5+ 0 :last 1)
(check-eq "ALU_ELSE_AFTER+POP_AFTER+END_PROGRAM" (r700-run *st* 64) +r700-status-ended+)
(check-eq "ALU_ELSE_AFTER skipped R1.x=0" (r700-gpr-get *st* 1 0) 0)
(check-eq "ALU_POP_AFTER restored R2.x=0.5" (r700-gpr-get *st* 2 0) (fconst :f32 0.5))
(check-eq "stack empty" (r700-sp *st*) 0)

;;; ---- 3. DX9 LOOP_START / LOOP_END with aL relative constant indexing ----------------------------

(r700-reset *st*)
(r700-cfile-set *st* 0 0 (fconst :f32 1.0))
(r700-cfile-set *st* 1 0 (fconst :f32 2.0))
(r700-cfile-set *st* 2 0 (fconst :f32 3.0))
(r700-cfile-set *st* 3 0 (fconst :f32 4.0))
(r700-set-loop-const *st* 0 4 0 1) ; count=4, init=0, step=1
;; CF0: LOOP_START cf_const=0, addr=CF3 (skip target if count==0)
(r700-put-cf *st* 0 3 'cf_inst_loop_start :cf-const 0)
;; CF1: ALU @ q6 (1 slot): R0.x = R0.x + C[0 + aL].x
(r700-put-cf-alu *st* 1 6 0)
;; CF2: LOOP_END addr=CF1
(r700-put-cf *st* 2 1 'cf_inst_loop_end)
;; CF3: NOP EOP=1
(r700-put-cf *st* 3 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 6 'op2_inst_add 0 0 0 0 :src1-sel +r700-src-cfile-base+ :src1-chan 0
                  :src1-rel 1 :index-mode 4 :last 1)
(check-eq "DX9 loop ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "DX9 loop sum C[0..3] = 10.0" (r700-gpr-get *st* 0 0) (fconst :f32 10.0))
(check-eq "DX9 loop stack empty" (r700-sp *st*) 0)

;; DX9 LOOP_START with count=0 skips body; LOOP_START_NO_AL leaves aL unchanged
(r700-reset *st*)
(r700-set-loop-const *st* 0 0 5 1) ; count=0
(r700-set-loop-const *st* 1 3 10 2) ; count=3
(setf (r700-al *st*) 42)
;; CF0: LOOP_START cf_const=0 -> skip to CF3
(r700-put-cf *st* 0 3 'cf_inst_loop_start :cf-const 0)
(r700-put-cf-alu *st* 1 8 0) ; should be skipped
(r700-put-cf *st* 2 1 'cf_inst_loop_end)
;; CF3: LOOP_START_NO_AL cf_const=1 -> skip to CF6
(r700-put-cf *st* 3 6 'cf_inst_loop_start_no_al :cf-const 1)
(r700-put-cf-alu *st* 4 9 0) ; R1.x += 1 (3 times)
(r700-put-cf *st* 5 4 'cf_inst_loop_end)
(r700-put-cf *st* 6 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 8 'op2_inst_mov 0 0 +r700-src-1-int+ 0 :last 1)
(r700-put-alu-op2 *st* 9 'op2_inst_add_int 1 0 1 0 :src1-sel +r700-src-1-int+ :src1-chan 0 :last 1)
(check-eq "LOOP0+NO_AL ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "LOOP count=0 skipped R0.x=0" (r700-gpr-get *st* 0 0) 0)
(check-eq "LOOP_NO_AL ran 3x -> R1.x=3" (r700-gpr-get *st* 1 0) 3)
(check-eq "LOOP_NO_AL preserved aL=42" (r700-al *st*) 42)

;; ALU_CONTINUE + LOOP_CONTINUE: loop aL = 0..3, skip odd iterations (aL & 1 != 0), sum even (0 + 2 = 2)
(r700-reset *st*)
(r700-cfile-set *st* 0 0 0)
(r700-cfile-set *st* 1 0 1)
(r700-cfile-set *st* 2 0 2)
(r700-cfile-set *st* 3 0 3)
(r700-set-loop-const *st* 0 4 0 1)
(r700-put-cf *st* 0 6 'cf_inst_loop_start :cf-const 0)
;; CF1: ALU @ q8: R2.x = C[aL].x & 1
(r700-put-cf-alu *st* 1 8 0)
;; CF2: ALU_CONTINUE @ q9: PRED_SETE_INT(R2.x, 0) -> false (continue!) when odd
(r700-put-cf-alu *st* 2 9 0 :cf-inst 'cf_inst_alu_continue)
;; CF3: LOOP_CONTINUE -> CF5 (LOOP_END)
(r700-put-cf *st* 3 5 'cf_inst_loop_continue :cond 'cf_cond_false)
;; CF4: ALU @ q10: R0.x += C[aL].x (only even iterations!)
(r700-put-cf-alu *st* 4 10 0)
;; CF5: LOOP_END -> CF1
(r700-put-cf *st* 5 1 'cf_inst_loop_end)
;; CF6: NOP EOP=1
(r700-put-cf *st* 6 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 8 'op2_inst_and_int 2 0 +r700-src-cfile-base+ 0 :src0-rel 1 :index-mode 4
                  :src1-sel +r700-src-1-int+ :src1-chan 0 :last 1)
(r700-put-alu-op2 *st* 9 'op2_inst_pred_sete_int 0 0 2 0 :src1-sel +r700-src-0+ :src1-chan 0
                  :update-exec 1 :write-mask 0 :last 1)
(r700-put-alu-op2 *st* 10 'op2_inst_add_int 0 0 0 0 :src1-sel +r700-src-cfile-base+ :src1-chan 0
                  :src1-rel 1 :index-mode 4 :last 1)
(check-eq "LOOP_CONTINUE ended" (r700-run *st* 128) +r700-status-ended+)
(check-eq "LOOP_CONTINUE sum even(0,2) = 2" (r700-gpr-get *st* 0 0) 2)
(check-eq "LOOP_CONTINUE stack empty" (r700-sp *st*) 0)

;;; ---- 4. DX10 LOOP_START_DX10 + ALU_BREAK + LOOP_BREAK -------------------------------------------

(r700-reset *st*)
;; Loop: R0.x += 1 (int), break when R0.x >= 5 (i.e. keep going while R0.x < 5 -> PRED_SETGT_INT(5, R0.x))
;; CF0: LOOP_START_DX10 addr=CF5
(r700-put-cf *st* 0 5 'cf_inst_loop_start_dx10)
;; CF1: ALU @ q8 (1 slot): R0.x = R0.x + 1_int
(r700-put-cf-alu *st* 1 8 0)
;; CF2: ALU_BREAK @ q9 (2 slots: inst + lit): PRED_SETGT_INT(5, R0.x) -> false (break!) when R0.x >= 5
(r700-put-cf-alu *st* 2 9 1 :cf-inst 'cf_inst_alu_break)
;; CF3: LOOP_BREAK addr=CF4 (if inactive-break, jumps to LOOP_END)
(r700-put-cf *st* 3 4 'cf_inst_loop_break :cond 'cf_cond_false)
;; CF4: LOOP_END addr=CF1
(r700-put-cf *st* 4 1 'cf_inst_loop_end)
;; CF5: NOP EOP=1
(r700-put-cf *st* 5 0 'cf_inst_nop :end-of-program 1)
(r700-put-alu-op2 *st* 8 'op2_inst_add_int 0 0 0 0 :src1-sel +r700-src-1-int+ :src1-chan 0 :last 1)
(r700-put-alu-op2 *st* 9 'op2_inst_pred_setgt_int 0 0 +r700-src-literal+ 0 :src1-sel 0 :src1-chan 0
                  :update-exec 1 :write-mask 0 :last 1)
(r700-prog-put64 *st* 10 5 0)
(check-eq "DX10 loop+break ended" (r700-run *st* 100) +r700-status-ended+)
(check-eq "DX10 loop broke at R0.x = 5" (r700-gpr-get *st* 0 0) 5)
(check-eq "DX10 loop stack empty" (r700-sp *st*) 0)

;;; ---- 5. CALL / RETURN subroutines ---------------------------------------------------------------

(r700-reset *st*)
(r700-gpr-set *st* 0 0 10)
;; CF0: CALL -> CF3 (call_count=1)
(r700-put-cf *st* 0 3 'cf_inst_call :call-count 1)
;; CF1: CALL -> CF3 (call_count=1)
(r700-put-cf *st* 1 3 'cf_inst_call :call-count 1)
;; CF2: NOP EOP=1
(r700-put-cf *st* 2 0 'cf_inst_nop :end-of-program 1)
;; CF3 (subroutine): ALU @ q6 (R0.x += 7), then CF4 RETURN
(r700-put-cf-alu *st* 3 6 1)
(r700-put-cf *st* 4 0 'cf_inst_return)
(r700-put-alu-op2 *st* 6 'op2_inst_add_int 0 0 0 0 :src1-sel +r700-src-literal+ :src1-chan 0 :last 1)
(r700-prog-put64 *st* 7 7 0)
(check-eq "CALL/RETURN ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "CALL/RETURN R0.x = 10+7+7 = 24" (r700-gpr-get *st* 0 0) 24)
(check-eq "CALL/RETURN stack empty" (r700-sp *st*) 0)

;;; ---- 6. Scratch, Mem Export/Read, LDS, KILL, GS Emit/Cut ----------------------------------------

(r700-reset *st*)
(r700-gpr-set4 *st* 1 #x11223344 #x55667788 #x99AABBCC #xDDEEFF00)
;; CF0: MEM_SCRATCH write R1 -> scratch[2] (elem_size=3 -> 4 dwords, dword addr 8..11)
(r700-put-mem-export *st* 0 2 0 1 'cf_inst_mem_scratch :elem-size 3 :array-size 15 :comp-mask 15)
;; CF1: VTX @ q6 (1 fetch: MEM_OP_RD_SCRATCH -> R2)
(r700-put-cf *st* 1 6 'cf_inst_vtx :count 0)
;; CF2: EMIT_VERTEX, CF3: EMIT_CUT_VERTEX, CF4: CUT_VERTEX EOP=1
(r700-put-cf *st* 2 0 'cf_inst_emit_vertex)
(r700-put-cf *st* 3 0 'cf_inst_emit_cut_vertex)
(r700-put-cf *st* 4 0 'cf_inst_cut_vertex :end-of-program 1)
;; q6..q7: MEM_RD_SCRATCH array_base=2, elem_size=3 -> R2.xyzw
(r700-prog-put128 *st* 6
                  (r700-word mem_rd_word0 :vtx_inst 2 :elem_size 3 :mem_op 0)
                  (r700-word mem_rd_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3)
                  (r700-word mem_rd_word2 :array_base 2 :array_size 15)
                  0)
(check-eq "Scratch+GS ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "Scratch round-trip R2.x" (r700-gpr-get *st* 2 0) #x11223344)
(check-eq "Scratch round-trip R2.w" (r700-gpr-get *st* 2 3) #xDDEEFF00)
(check-eq "GS emit-count = 2" (r700-emit-count *st*) 2)
(check-eq "GS cut-count = 2" (r700-cut-count *st*) 2)

;; LDS write/read + VTX_INST_SEMANTIC + FMT_8_8_8_8 UNORM + TEX_INST_LD + CF_PIXEL_Z + CF_COND_BOOL
(r700-reset *st*)
(r700-set-bool-const *st* 3 1)
(r700-gpr-set4 *st* 5 #xAABBCCDD #x11223344 #x55667788 #x99001122)
(setf (aref (r700-sem-gpr *st*) 7) 6) ; semantic_id 7 -> R6
(r700-vbuf-set *st* 1 64 16 4 26 0 0) ; FMT_8_8_8_8 UNORM unsigned at byte 64
(r700-mem-write32 *st* 64 #xFF0000FF)  ; R=255(1.0), G=0(0.0), B=0(0.0), A=255(1.0)
;; 2x2 texture at byte 128, texel (1,1) = offset 128 + 3*16 = 176
(r700-tex-set *st* 1 128 2 2 1 1)
(r700-mem-write32 *st* 176 (fconst :f32 0.125))
(r700-gpr-set4 *st* 9 1 1 0 0) ; integer coords (1, 1) for TEX_INST_LD
;; CF0: PUSH cond=BOOL(3) (passes!)
(r700-put-cf *st* 0 5 'cf_inst_push :cond 'cf_cond_bool :cf-const 3)
;; CF1: VTX_TC @ q8 (3 fetches: LDS write R5->lds[1], LDS read lds[1]->R7, VTX_INST_SEMANTIC 7->R6)
(r700-put-cf *st* 1 8 'cf_inst_vtx_tc :count 2)
;; CF2: TEX @ q14 (1 fetch: TEX_INST_LD res=1 src=R9 -> R8)
(r700-put-cf *st* 2 14 'cf_inst_tex :count 0)
;; CF3: EXPORT CF_PIXEL_Z (array_base=61, type=0) from R8.x
(r700-put-export *st* 3 61 0 8 :cf-inst 'cf_inst_export_done)
;; CF4: POP 1 + WAIT_ACK -> CF5 NOP EOP=1
(r700-put-cf *st* 4 0 'cf_inst_pop :pop-count 1)
(r700-put-cf *st* 5 0 'cf_inst_wait_ack :end-of-program 1)
;; q8..q9: MEM_OP_LOCAL_DS_WRITE (mem_op=4) from R5 -> dst_index=1
(r700-prog-put128 *st* 8
                  (r700-word mem_dsw_word0 :vtx_inst 2 :mem_op 4 :src_gpr 5
                             :src_sel_x 0 :src_sel_y 1 :src_sel_z 2 :src_sel_w 3)
                  (r700-word mem_dsw_word1 :dst_index 1)
                  (r700-word mem_dsw_word2 :burst_cnt 0)
                  0)
;; q10..q11: MEM_OP_LOCAL_DS_READ (mem_op=5) from rd_offset=1 -> R7
(r700-prog-put128 *st* 10
                  (r700-word mem_dsr_word0 :vtx_inst 2 :mem_op 5 :rd_offset 1)
                  (r700-word mem_dsr_word1 :dst_gpr 7 :dst_wr_x 1 :dst_wr_y 1 :dst_wr_z 1 :dst_wr_w 1)
                  (r700-word mem_dsr_word2 :burst_cnt 0)
                  0)
;; q12..q13: VTX_INST_SEMANTIC (1) semantic_id=7, buf=1, FMT_8_8_8_8 UNORM
(r700-prog-put128 *st* 12
                  (r700-word vtx_word0 :vtx_inst 1 :fetch_type 2 :buffer_id 1)
                  (r700-word vtx_word1_sem :semantic_id 7 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                             :data_format 26 :num_format_all 0 :format_comp_all 0)
                  0 0)
;; q14..q15: TEX_INST_LD (3) res=1, src=R9 -> R8
(r700-put-tex *st* 14 'tex_inst_ld 1 9 8 :coord-x 0 :coord-y 0)
(check-eq "LDS+SEM+LD+Z ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "LDS round-trip R7.x" (r700-gpr-get *st* 7 0) #xAABBCCDD)
(check-eq "LDS round-trip R7.w" (r700-gpr-get *st* 7 3) #x99001122)
(check-eq "VTX_SEMANTIC FMT_8_8_8_8 R6.x=1.0" (r700-gpr-get *st* 6 0) (fconst :f32 1.0))
(check-eq "VTX_SEMANTIC FMT_8_8_8_8 R6.y=0.0" (r700-gpr-get *st* 6 1) 0)
(check-eq "VTX_SEMANTIC FMT_8_8_8_8 R6.w=1.0" (r700-gpr-get *st* 6 3) (fconst :f32 1.0))
(check-eq "TEX_INST_LD + CF_PIXEL_Z = 0.125" (r700-exp-z *st*) (fconst :f32 0.125))
(check-eq "CF_PIXEL_Z written flag" (r700-exp-z-written *st*) 1)

;; KILLGT in PS inhibits VALID_PIXEL_MODE export
(r700-reset *st*)
(setf (r700-stage *st*) +r700-stage-ps+)
(r700-gpr-set4 *st* 0 (fconst :f32 1.0) (fconst :f32 0.5) 0 0)
(r700-put-cf-alu *st* 0 4 0)
(r700-put-export *st* 1 0 0 0 :cf-inst 'cf_inst_export_done :valid-pixel-mode 1 :end-of-program 1)
(r700-put-alu-op2 *st* 4 'op2_inst_killgt 0 0 0 0 :src1-sel 0 :src1-chan 1 :write-mask 0 :last 1)
(check-eq "KILLGT run ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "KILLGT cleared valid" (r700-valid *st*) 0)
(check-eq "KILLGT inhibited VPM export" (r700-exp-pix-mask *st*) 0)

;;; ---- 7. Full end-to-end VS (CALL_FS + VTX + endian swap + MVP DOT4 + EXPORT) -> PS (TEX + KC0) --

;; Vertex Shader: fetches vertex 1 (big-endian float4 position + float2 UV) via CALL_FS,
;; transforms position by a 4x4 scale/translate matrix in C0..C3 using DOT4, exports POS0 & PARAM0.
(r700-reset *st*)
(setf (r700-stage *st*) +r700-stage-vs+
      (r700-fs-addr *st*) 4) ; fetch subroutine at CF4
;; Vertex buffer 0 at byte 0, stride 24 bytes (vec4 pos + vec2 uv): put vertex 1 at byte 24..47 in BIG ENDIAN!
(r700-vbuf-set *st* 0 0 64 24 35 0 0)
(r700-mem-write32 *st* 24 (r700-endian-swap32 (fconst :f32 1.0) 2))
(r700-mem-write32 *st* 28 (r700-endian-swap32 (fconst :f32 2.0) 2))
(r700-mem-write32 *st* 32 (r700-endian-swap32 (fconst :f32 3.0) 2))
(r700-mem-write32 *st* 36 (r700-endian-swap32 (fconst :f32 1.0) 2))
(r700-mem-write32 *st* 40 (r700-endian-swap32 (fconst :f32 0.75) 2)) ; U = 0.75 (col 1 of 2x2)
(r700-mem-write32 *st* 44 (r700-endian-swap32 (fconst :f32 0.25) 2)) ; V = 0.25 (row 0 of 2x2)
;; MVP matrix in C0..C3: scale(2, 3, 4) + translate(10, 20, 30)
(r700-cfile-set4 *st* 0 (fconst :f32 2.0) 0 0 (fconst :f32 10.0))
(r700-cfile-set4 *st* 1 0 (fconst :f32 3.0) 0 (fconst :f32 20.0))
(r700-cfile-set4 *st* 2 0 0 (fconst :f32 4.0) (fconst :f32 30.0))
(r700-cfile-set4 *st* 3 0 0 0 (fconst :f32 1.0))
;; Vertex index = 1 in R0.x
(r700-gpr-set *st* 0 0 1)
;; CF0: CALL_FS
(r700-put-cf *st* 0 0 'cf_inst_call_fs :call-count 1)
;; CF1: ALU @ q12 (16 slots: 4 DOT4 groups -> R3.xyzw)
(r700-put-cf-alu *st* 1 12 15)
;; CF2: EXPORT POS0 (array_base=60, type=1) from R3
(r700-put-export *st* 2 60 1 3 :cf-inst 'cf_inst_export_done)
;; CF3: EXPORT_DONE PARAM0 (array_base=0, type=2) from R2 (UV), EOP=1
(r700-put-export *st* 3 0 2 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
;; CF4 (FS): VTX @ q8 (2 fetches: count=1)
(r700-put-cf *st* 4 8 'cf_inst_vtx :count 1)
;; CF5 (FS): RETURN
(r700-put-cf *st* 5 0 'cf_inst_return)
;; VTX clause at q8..q11 (2 x 128-bit fetches with ENDIAN_8IN32=2)
(r700-put-vtx-fetch *st* 8 0 0 1 35 :offset 0 :endian-swap 2)  ; R1 = pos (FMT_32_32_32_32_FLOAT)
(r700-put-vtx-fetch *st* 10 0 0 2 30 :offset 16 :endian-swap 2) ; R2 = uv  (FMT_32_32_FLOAT)
;; ALU clause at q12..q27: R3.c = dot4(R1, C[c]) for c = 0..3
(dotimes (c 4)
  (let ((q (+ 12 (* c 4))))
    (dotimes (k 4)
      (r700-put-alu-op2 *st* (+ q k) 'op2_inst_dot4 3 c 1 k
                        :src1-sel (+ +r700-src-cfile-base+ c) :src1-chan k
                        :write-mask (if (= k 0) 1 0) :last (if (= k 3) 1 0)))))
(check-eq "VS ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "VS POS0.x = 1*2+10 = 12.0" (r700-exp-pos-get *st* 0 0) (fconst :f32 12.0))
(check-eq "VS POS0.y = 2*3+20 = 26.0" (r700-exp-pos-get *st* 0 1) (fconst :f32 26.0))
(check-eq "VS POS0.z = 3*4+30 = 42.0" (r700-exp-pos-get *st* 0 2) (fconst :f32 42.0))
(check-eq "VS POS0.w = 1.0" (r700-exp-pos-get *st* 0 3) (fconst :f32 1.0))
(let ((u (r700-exp-param-get *st* 0 0))
      (v (r700-exp-param-get *st* 0 1)))
  (check-eq "VS PARAM0.x = 0.75" u (fconst :f32 0.75))
  (check-eq "VS PARAM0.y = 0.25" v (fconst :f32 0.25))
  ;; Pixel Shader: takes VS PARAM0 (u, v) in R0, samples 2x2 texture 0, multiplies by KC0[0] tint with clamp, exports MRT0
  (r700-reset *st*)
  (setf (r700-stage *st*) +r700-stage-ps+)
  (r700-gpr-set4 *st* 0 u v 0 0)
  ;; 2x2 RGBA32F texture at byte 256; texel (1,0) is at offset 256 + 16 = 272
  (r700-tex-set *st* 0 256 2 2 1 3)
  (r700-mem-write32 *st* 272 (fconst :f32 0.5))
  (r700-mem-write32 *st* 276 (fconst :f32 0.8))
  (r700-mem-write32 *st* 280 (fconst :f32 0.25))
  (r700-mem-write32 *st* 284 (fconst :f32 1.0))
  ;; Tint in KCache bank 0, vec 0: (2.0, 2.0, 2.0, 1.0) -> (1.0, 1.0 clamped!, 0.5, 1.0)
  (r700-kcache-set4 *st* 0 0 (fconst :f32 2.0) (fconst :f32 2.0) (fconst :f32 2.0) (fconst :f32 1.0))
  ;; CF0: TEX @ q4 (2 fetches: SAMPLE + RESINFO -> R1 and R2)
  (r700-put-cf *st* 0 4 'cf_inst_tex :count 1)
  ;; CF1: ALU @ q8 (4 slots: R1.xyzw = clamp(R1 * KC0[0]))
  (r700-put-cf-alu *st* 1 8 3 :kcache-bank0 0 :kcache-mode0 1 :kcache-addr0 0)
  ;; CF2: EXPORT_DONE MRT0 (array_base=0, type=0) from R1, EOP=1
  (r700-put-export *st* 2 0 0 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
  ;; TEX clause
  (r700-put-tex *st* 4 'tex_inst_sample 0 0 1)
  (r700-put-tex *st* 6 'tex_inst_get_texture_resinfo 0 0 2)
  ;; ALU clause
  (dotimes (c 4)
    (r700-put-alu-op2 *st* (+ 8 c) 'op2_inst_mul 1 c 1 c
                      :src1-sel +r700-src-kc0-base+ :src1-chan c :clamp 1 :last (if (= c 3) 1 0)))
  (check-eq "PS ended" (r700-run *st* 64) +r700-status-ended+)
  (check-eq "PS MRT0.r = 1.0" (r700-exp-pix-get *st* 0 0) (fconst :f32 1.0))
  (check-eq "PS MRT0.g = 1.0 (clamped)" (r700-exp-pix-get *st* 0 1) (fconst :f32 1.0))
  (check-eq "PS MRT0.b = 0.5" (r700-exp-pix-get *st* 0 2) (fconst :f32 0.5))
  (check-eq "PS MRT0.a = 1.0" (r700-exp-pix-get *st* 0 3) (fconst :f32 1.0))
  (check-eq "PS RESINFO w = 2.0" (r700-gpr-get *st* 2 0) (fconst :f32 2.0))
  (check-eq "PS RESINFO mips = 3.0" (r700-gpr-get *st* 2 3) (fconst :f32 3.0)))

;;; ---- 8. TEX query & gradient instructions (GET_NUMBER_OF_SAMPLES, GET_COMP_TEX_LOD, GET_LERP, KEEP_GRADIENTS)

(r700-reset *st*)
(r700-tex-set *st* 2 0 16 8 1 4)
(r700-tex-samples-set *st* 2 4)
;; Coordinates in R0: (0.25, 0.5, 0.0, 0.0) -> scaled (4.0, 4.0) - 0.5 = (3.5, 3.5) -> lerp (0.5, 0.5)
(r700-gpr-set4 *st* 0 (fconst :f32 0.25) (fconst :f32 0.5) 0 0)
;; Gradients in R1: grad-h = (0.25, 0.0, 0.0, 0.0) -> 0.25*16 = 4.0 -> rho2 = 16 -> log2(4) = 2.0
(r700-gpr-set4 *st* 1 (fconst :f32 0.25) 0 0 0)
;; CF0: TEX @ q2 (7 instructions: SET_GRAD_H, KEEP_GRADIENTS, GET_GRAD_H, GET_NUMBER_OF_SAMPLES,
;;                 GET_COMP_TEX_LOD bias=0, GET_COMP_TEX_LOD bias=+2.0, GET_LERP bias=+0.5)
(r700-put-cf *st* 0 2 'cf_inst_tex :count 6)
(r700-put-cf *st* 1 0 'cf_inst_nop :end-of-program 1)
(r700-put-tex *st* 2 'tex_inst_set_gradients_h 2 1 0)
(r700-put-tex *st* 4 'tex_inst_keep_gradients 2 0 2 :dst-sel-w 5) ; border colour (0,0,0), W=1.0 via sel_1
(r700-put-tex *st* 6 'tex_inst_get_gradients_h 2 0 3)
(r700-put-tex *st* 8 'tex_inst_get_number_of_samples 2 0 4)
(r700-put-tex *st* 10 'tex_inst_get_comp_tex_lod 2 0 5 :lod-bias 0)
(r700-put-tex *st* 12 'tex_inst_get_comp_tex_lod 2 0 6 :lod-bias 32) ; +2.0 -> unclamped 4.0, clamped 3.0
(r700-put-tex *st* 14 'tex_inst_get_lerp 2 0 7 :lod-bias 8)          ; +0.5 -> lod 2.5 -> mip lerp 0.5
(check-eq "TEX query/grad ended" (r700-run *st* 64) +r700-status-ended+)
(check-eq "KEEP_GRADIENTS border X=0.0" (r700-gpr-get *st* 2 0) 0)
(check-eq "KEEP_GRADIENTS sel_1 W=1.0" (r700-gpr-get *st* 2 3) (fconst :f32 1.0))
(check-eq "KEEP_GRADIENTS retained grad-h.x" (r700-gpr-get *st* 3 0) (fconst :f32 0.25))
(check-eq "GET_NUMBER_OF_SAMPLES w=16" (r700-gpr-get *st* 4 0) 16)
(check-eq "GET_NUMBER_OF_SAMPLES h=8" (r700-gpr-get *st* 4 1) 8)
(check-eq "GET_NUMBER_OF_SAMPLES d=1" (r700-gpr-get *st* 4 2) 1)
(check-eq "GET_NUMBER_OF_SAMPLES samples=4" (r700-gpr-get *st* 4 3) 4)
(check-eq "GET_COMP_TEX_LOD clamped=2.0" (r700-gpr-get *st* 5 0) (fconst :f32 2.0))
(check-eq "GET_COMP_TEX_LOD unclamped=2.0" (r700-gpr-get *st* 5 1) (fconst :f32 2.0))
(check-eq "GET_COMP_TEX_LOD bias+2 clamped=3.0" (r700-gpr-get *st* 6 0) (fconst :f32 3.0))
(check-eq "GET_COMP_TEX_LOD bias+2 unclamped=4.0" (r700-gpr-get *st* 6 1) (fconst :f32 4.0))
(check-eq "GET_LERP horiz=0.5" (r700-gpr-get *st* 7 0) (fconst :f32 0.5))
(check-eq "GET_LERP vert=0.5" (r700-gpr-get *st* 7 1) (fconst :f32 0.5))
(check-eq "GET_LERP slice=0.0" (r700-gpr-get *st* 7 2) 0)
(check-eq "GET_LERP mip=0.5" (r700-gpr-get *st* 7 3) (fconst :f32 0.5))

;;; ---- 9. Refusal on undescribed CF opcode --------------------------------------------------------

(r700-reset *st*)
(r700-prog-put64 *st* 0 0 (ash 63 23))
(check-eq "unknown CF opcode refused" (r700-run *st* 64) +r700-status-refused+)

(format t "r700_exec: ~D checks, ~D failed~%" *checks* *fails*)
(unless (= *fails* 0) (error "r700_exec failed"))
