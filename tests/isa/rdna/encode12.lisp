;;;; encode12.lisp - RDNA 4 (gfx1201) encoder against llvm-mc's disassembler (rdna_encode_llvm_gfx1201).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each line is an instruction as LLVM's AMDGPU disassembler prints it for
;;;; gfx1201, a bar, and the dwords src/isa/rdna/encode.lisp writes for it
;;;; (little-endian bytes); tests/isa/rdna/encode.cmake disassembles the bytes
;;;; with llvm-mc -mcpu=gfx1201 and requires the same text. Covers 32-bit,
;;;; 64-bit, and 96-bit RDNA 4 encodings (ALU, SMEM, VDSDIR, VDS, VBUFFER,
;;;; VFLAT, VSCRATCH, VGLOBAL, VIMAGE, VSAMPLE, VEXPORT, split waits).

(in-package :isa.rdna)

(defun en-bytes (word n)
  (format nil "~{~A~^,~}" (loop for i below (* 4 n) collect (format nil "0x~(~2,'0X~)" (ldb (byte 8 (* 8 i)) word)))))

(defun en-line (text word n)
  (format t "~A|[~A]~%" text (en-bytes word n)))

(defmacro en (text enc &rest args)
  `(multiple-value-bind (w n) (,enc ,@args) (en-line ,text w n)))

;; one-dword VALU/SALU, VOP3, inline constants, literal
(en "v_add_nc_u32_e32 v5, v1, v2" rdna-encode 'v_add_nc_u32 :vdst 5 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
(en "v_not_b32_e32 v7, v3" rdna-encode 'v_not_b32 :vdst 7 :src0 (rdna-vgpr-operand 3))
(en "v_cmp_ne_u32_e32 vcc_lo, 0, v4" rdna-encode 'v_cmp_ne_u32 :src0 (rdna-inline-operand 0) :vsrc1 4)
(en "v_cndmask_b32_e32 v5, v1, v2, vcc_lo" rdna-encode 'v_cndmask_b32 :vdst 5 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
(en "v_lshlrev_b32_e32 v2, 10, v1" rdna-encode 'v_lshlrev_b32 :vdst 2 :src0 (rdna-inline-operand 10) :vsrc1 1)
(en "v_add_nc_u32_e64 v6, -1, s10" rdna-encode-vop3 'v_add_nc_u32 :vdst 6 :src0 (rdna-inline-operand #xFFFFFFFF) :src1 10)
(en "v_cndmask_b32_e64 v5, 0, 1, s20" rdna-encode-vop3 'v_cndmask_b32 :vdst 5 :src0 (rdna-inline-operand 0)
    :src1 (rdna-inline-operand 1) :src2 20)
(en "v_fma_f32 v5, v1, v2, v3" rdna-encode-vop3 'v_fma_f32 :vdst 5 :src0 (rdna-vgpr-operand 1)
    :src1 (rdna-vgpr-operand 2) :src2 (rdna-vgpr-operand 3))
(multiple-value-bind (w n) (rdna-encode 'v_mov_b32 :vdst 9 :src0 +src-literal+)
  (en-line "v_mov_b32_e32 v9, 0x12345678" (logior w (ash #x12345678 32)) (1+ n)))
(en "s_mov_b32 s21, -1" rdna-encode 's_mov_b32 :sdst 21 :ssrc0 (rdna-inline-operand #xFFFFFFFF))
(en "s_mov_b32 s0, null" rdna-encode 's_mov_b32 :sdst 0 :ssrc0 +src-null+)
(en "s_lshl_b32 s10, s2, 6" rdna-encode 's_lshl_b32 :sdst 10 :ssrc0 2 :ssrc1 (rdna-inline-operand 6))
(en "s_add_co_u32 s0, s1, s2" rdna-encode 's_add_co_u32 :sdst 0 :ssrc0 1 :ssrc1 2)
;; SMEM
(en "s_load_b32 s0, s[2:3], 0x10" rdna-encode 's_load_b32 :sdata 0 :sbase 1 :ioffset #x10 :soffset +src-null+)
(en "s_load_b64 s[8:9], s[0:1], 0x10" rdna-encode 's_load_b64 :sdata 8 :sbase 0 :ioffset #x10 :soffset +src-null+)
(en "s_load_b128 s[4:7], s[0:1], 0x8" rdna-encode 's_load_b128 :sdata 4 :sbase 0 :ioffset #x8 :soffset +src-null+)
;; VDSDIR and VDS
(en "ds_param_load v0, attr1.x wait_va_vdst:2 wait_vm_vsrc:0" rdna-encode 'ds_param_load :vdst 0 :attr 1 :attr-chan 0 :wait-va-vdst 2)
(en "ds_add_u32 v0, v1" rdna-encode 'ds_add_u32 :addr 0 :data0 1)
;; 96-bit VGLOBAL, VFLAT, VSCRATCH, VBUFFER, VIMAGE, VSAMPLE (RSRC and SAMP are SGPR indices in gfx12)
(en "global_load_b32 v1, v0, s[4:5] offset:4" rdna-encode 'global_load_b32 :vdst 1 :vaddr 0 :saddr 4 :ioffset 4)
(en "global_store_b32 v0, v5, s[4:5] offset:512" rdna-encode 'global_store_b32 :vaddr 0 :vsrc 5 :saddr 4 :ioffset 512)
(en "flat_load_b32 v0, v[1:2] offset:16" rdna-encode 'flat_load_b32 :vdst 0 :vaddr 1 :saddr +src-null+ :ioffset 16)
(en "scratch_load_b32 v0, v1, off offset:16" rdna-encode 'scratch_load_b32 :vdst 0 :vaddr 1 :saddr +src-null+ :sve 1 :ioffset 16)
(en "buffer_load_b32 v0, v1, s[4:7], null offen" rdna-encode 'buffer_load_b32 :vdata 0 :vaddr 1 :rsrc 4 :soffset +src-null+ :offen 1)
(en "image_load v[0:3], v4, s[8:15] dmask:0xf dim:SQ_RSRC_IMG_1D"
    rdna-encode 'image_load :vdata 0 :vaddr0 4 :rsrc 8 :dmask 15 :dim 0)
(en "image_sample v[0:3], [v4, v5], s[8:15], s[16:19] dmask:0xf dim:SQ_RSRC_IMG_2D"
    rdna-encode 'image_sample :vdata 0 :vaddr0 4 :vaddr1 5 :rsrc 8 :samp 16 :dmask 15 :dim 1)
;; VEXPORT
(en "export mrt0, v0, v1, v2, v3 done" rdna-encode 'export :en 15 :target 0 :done 1 :vsrc0 0 :vsrc1 1 :vsrc2 2 :vsrc3 3)
;; split wait counters and s_endpgm
(en "s_wait_loadcnt 0x0" rdna-encode 's_wait_loadcnt :simm16 0)
(en "s_wait_storecnt 0x0" rdna-encode 's_wait_storecnt :simm16 0)
(en "s_wait_kmcnt 0x0" rdna-encode 's_wait_kmcnt :simm16 0)
(en "s_wait_dscnt 0x0" rdna-encode 's_wait_dscnt :simm16 0)
(en "s_endpgm" rdna-encode 's_endpgm)
