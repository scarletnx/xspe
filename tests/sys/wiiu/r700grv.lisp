;;;; r700grv.lisp - tests for AMD R700 -> core:grv -> SPIR-V lifting (src/sys/wiiu/r700grv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.r700grv
  (:use :cl :core :isa.r700 :r700grv))

(in-package :test.r700grv)

(defvar *fail* 0)

(defun chk (name got want)
  (unless (eql got want)
    (format t "FAIL ~A: got ~S want ~S~%" name got want)
    (incf *fail*)))

(defun chk-true (name cond)
  (unless cond
    (format t "FAIL ~A: expected true~%" name)
    (incf *fail*)))

(defun put-qword (arr q w0 w1)
  (setf (aref arr (* q 2)) w0
        (aref arr (+ (* q 2) 1)) w1))

(defun compile-to-spv (stage)
  (shade-iface-copy isel:*gs-iface* *r700grv-iface*)
  (isel:grvspv-compile-iface stage :sb-set 1 :sb-base 2 :sb-readonly 1))

(defun run-r700grv-tests ()
  (let ((p (make-r700-prog)))
    ;; 1. Vertex shader: CALL_FS (VTX_INST_SEMANTIC FLOAT_32_32_32) -> KCache UBO DOT4/MULADD -> POS0 + PARAM0
    (r700grv-reset-prog p 0)
    (setf (r7p-nsem p) 2
          (aref (r7p-sem-map p) 0) 0 ; sem 0 -> R1
          (aref (r7p-sem-map p) 1) 1 ; sem 1 -> R2
          (r7p-nvs-out p) 1
          (aref (r7p-vs-out-id p) 0) #x00000000) ; PARAM0 -> semantic 0
    ;; Fetch shader: CF_INST_VTX (addr=2, count=1 -> 2 fetches), CF_INST_RETURN (eop=1)
    (let ((fs (r7p-fs-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_vtx :count 1)
        (put-qword fs 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_return :end-of-program 1)
        (put-qword fs 1 w0 w1))
      ;; Fetch 0: sem 0 (R1), buf 0, off 0, FMT_32_32_32_FLOAT (48), SCALED(2), ENDIAN_8IN32(2)
      (setf (aref fs 4) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id 0 :src_gpr 0 :src_sel_x 0)
            (aref fs 5) (r700-word vtx_word1_sem :semantic_id 0 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 5
                                   :data_format 48 :num_format_all 2 :format_comp_all 0)
            (aref fs 6) (r700-word vtx_word2 :offset 0 :endian_swap 2)
            (aref fs 7) 0)
      ;; Fetch 1: sem 1 (R2), buf 1, off 4, FMT_32_32_FLOAT (30), SCALED(2), ENDIAN_8IN32(2)
      (setf (aref fs 8) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id 1 :src_gpr 0 :src_sel_x 0)
            (aref fs 9) (r700-word vtx_word1_sem :semantic_id 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 4 :dst_sel_w 5
                                   :data_format 30 :num_format_all 2 :format_comp_all 0)
            (aref fs 10) (r700-word vtx_word2 :offset 4 :endian_swap 2)
            (aref fs 11) 0)
      (setf (r7p-fs-nwords p) 12))
    ;; Main VS CF: q0=CALL_FS, q1=ALU(addr=4, cnt=4, KC0 bank=0 mode=1), q2=EXPORT POS0(R3), q3=EXPORT_DONE PARAM0(R2)
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_call_fs)
        (put-qword w 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 4 4 :kcache-bank0 0 :kcache-mode0 1 :kcache-addr0 0)
        (put-qword w 1 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 3 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 2 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 0 2 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 3 w0 w1))
      ;; ALU group at q4..q7: R3.x = DOT4(R1, KC0[0]), then q8: R3.y = MULADD(R1.y, 1.0f, KC0[1].y), R3.zw = R1.zw
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 0 1 0 :src1-sel 128 :src1-chan 0 :last 0)
        (put-qword w 4 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 1 1 1 :src1-sel 128 :src1-chan 1 :write-mask 0 :last 0)
        (put-qword w 5 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 2 1 2 :src1-sel 128 :src1-chan 2 :write-mask 0 :last 0)
        (put-qword w 6 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 3 1 3 :src1-sel 128 :src1-chan 3 :write-mask 0 :last 1)
        (put-qword w 7 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op3 'op3_inst_muladd 3 1 1 1 249 0 129 1 :last 1)
        (put-qword w 8 w0 w1))
      (setf (r7p-nwords p) 18))
    (chk "vs-translate" (r700grv-translate p) 1)
    (chk "vs-vbuf-mask" (r7p-vbuf-mask p) 3)
    (chk "vs-ubo-mask" (r7p-ubo-mask p) 1)
    (let ((nw (compile-to-spv (gfx-code shade-stage vertex))))
      (chk-true "vs-spv-ok" (> nw 20))
      (chk "vs-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "vs-spv-why" isel::*grvspv-why* 0))

    ;; 2. Pixel shader: varying R0 + FragCoord R1 -> TEX_INST_SAMPLE(unit 0) -> ALU_PUSH_BEFORE PRED_SETGT -> ELSE -> POP -> PIX0
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0        ; R0 = semantic 0
          (r7p-ps-in0 p) (logior 1 (ash 1 8) (ash 1 10)) ; NUM_INTERP=1, POSITION_ENA=1, POSITION_ADDR=1
          (aref (r7p-tex-dim p) 0) 1)       ; 2D texture on unit 0
    (let ((w (r7p-words p)))
      ;; q0: TEX clause at q6, count=0 (1 fetch)
      (multiple-value-bind (w0 w1) (r700-enc-cf 6 'cf_inst_tex :count 0)
        (put-qword w 0 w0 w1))
      ;; q1: ALU_PUSH_BEFORE at q8, count=0: PRED_SETGT(R0.x, 0.5f) update_exec=1
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 8 0 :cf-inst 'cf_inst_alu_push_before)
        (put-qword w 1 w0 w1))
      ;; q2: ALU at q9, count=0: R2.x = ADD(R2.x, C0.x) [then branch]
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 9 0 :cf-inst 'cf_inst_alu)
        (put-qword w 2 w0 w1))
      ;; q3: ELSE
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_else)
        (put-qword w 3 w0 w1))
      ;; q4: ALU_POP_AFTER at q10, count=0: R2.x = MUL_IEEE(R2.x, 0.5f) [else branch]
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 10 0 :cf-inst 'cf_inst_alu_pop_after)
        (put-qword w 4 w0 w1))
      ;; q5: EXPORT_DONE PIX0 from R2 (EOP=1)
      (multiple-value-bind (w0 w1) (r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 5 w0 w1))
      ;; q6..q7: TEX_INST_SAMPLE(16) res=0 src=R0 dst=R2
      (setf (aref w 12) (r700-word tex_word0 :tex_inst 16 :resource_id 0 :src_gpr 0)
            (aref w 13) (r700-word tex_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                   :coord_type_x 1 :coord_type_y 1)
            (aref w 14) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 4 :src_sel_w 5)
            (aref w 15) 0)
      ;; q8: PRED_SETGT(R0.x, 0.5f) update_exec=1
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_pred_setgt 0 0 0 0 :src1-sel 252 :update-exec 1 :write-mask 0 :last 1)
        (put-qword w 8 w0 w1))
      ;; q9: R2.x = ADD(R2.x, C0.x)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_add 2 0 2 0 :src1-sel 256 :src1-chan 0 :clamp 1 :last 1)
        (put-qword w 9 w0 w1))
      ;; q10: R2.x = MUL_IEEE(R2.x, 0.5f)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mul_ieee 2 0 2 0 :src1-sel 252 :last 1)
        (put-qword w 10 w0 w1))
      (setf (r7p-nwords p) 22))
    (chk "ps-translate" (r700grv-translate p) 1)
    (chk "ps-tex-mask" (r7p-tex-mask p) 1)
    (chk "ps-uses-ureg" (r7p-uses-ureg p) 1)
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "ps-spv-ok" (> nw 20))
      (chk "ps-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "ps-spv-why" isel::*grvspv-why* 0))

    ;; 3. Explicit refusal on unmodelled CF opcode (CF_INST_EMIT_VERTEX = 21)
    (r700grv-reset-prog p 0)
    (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_emit_vertex :end-of-program 1)
      (put-qword (r7p-words p) 0 w0 w1))
    (setf (r7p-nwords p) 2)
    (chk "refuse-cf-ret" (r700grv-translate p) 0)
    (chk-true "refuse-cf-why" (> (r7p-why p) 0))
    (chk-true "refuse-cf-op" (>= (r7p-failed-op p) 0)))

  (format t "wiiu_r700grv: ~D failures~%" *fail*))

(run-r700grv-tests)
