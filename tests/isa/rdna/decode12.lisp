;;;; decode12.lisp - the RDNA decoder on llvm-mc's gfx1201 words, RDNA 4's (after dectable.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Instructions assembled by LLVM 23.1.6 `llvm-mc --triple=amdgcn
;;;; -mcpu=gfx1201 -show-encoding` [LLVMMC-AMDGPU] (the bytes in the
;;;; comments): each one's name and length in dwords. What gfx12 changed:
;;;; split wait counters (s_wait_loadcnt/storecnt/kmcnt/dscnt), SOP2
;;;; literal-only s_fmaak_f32/s_fmamk_f32, NULL at 124 and M0 at 125, VDSDIR
;;;; and VDS, 96-bit VBUFFER/VFLAT/VSCRATCH/VGLOBAL/VIMAGE/VSAMPLE (no NSA),
;;;; VEXPORT (export), and VOPD with and without its literal.

(in-package :isa.rdna)

(format t "NULL ~D, M0 ~D~%" +src-null+ +src-m0+)
(llvm "s_add_co_u32 s0, s1, 0x12345678" #x01 #xff #x00 #x80 #x78 #x56 #x34 #x12)
(llvm "s_fmaak_f32 s0, s1, s2, 0x3f800000" #x01 #x02 #x80 #xa2 #x00 #x00 #x80 #x3f)
(llvm "s_fmamk_f32 s0, s1, 0x40490fdb, s2" #x01 #x02 #x00 #xa3 #xdb #x0f #x49 #x40)
(llvm "s_mov_b32 s0, 0x12345678" #xff #x00 #x80 #xbe #x78 #x56 #x34 #x12)
(llvm "s_mov_b32 s0, null" #x7c #x00 #x80 #xbe)
(llvm "s_setreg_imm32_b32 hwreg(HW_REG_WAVE_MODE), 5" #x01 #xf8 #x80 #xb9 #x05 #x00 #x00 #x00)
(llvm "s_endpgm" #x00 #x00 #xb0 #xbf)
(llvm "s_wait_loadcnt 0x0" #x00 #x00 #xc0 #xbf)
(llvm "s_wait_storecnt 0x0" #x00 #x00 #xc1 #xbf)
(llvm "s_wait_kmcnt 0x0" #x00 #x00 #xc7 #xbf)
(llvm "s_wait_dscnt 0x0" #x00 #x00 #xc6 #xbf)
(llvm "s_load_b32 s0, s[2:3], 0x10" #x01 #x00 #x00 #xf4 #x10 #x00 #x00 #xf8)
(llvm "v_add_f32_e32 v0, 2.0, v1" #xf4 #x02 #x00 #x06)
(llvm "v_fmaak_f32 v0, v1, v2, 0x3f800000" #x01 #x05 #x00 #x5a #x00 #x00 #x80 #x3f)
(llvm "v_fmamk_f32 v0, v1, 0x40490fdb, v2" #x01 #x05 #x00 #x58 #xdb #x0f #x49 #x40)
(llvm "v_cmp_eq_u32_e32 vcc_lo, v0, v1" #x00 #x03 #x94 #x7c)
(llvm "v_mov_b32_e64 v0, v1" #x00 #x00 #x81 #xd5 #x01 #x01 #x01 #x02)
(llvm "v_cmp_lt_f32_e64 s0, v1, v2" #x00 #x00 #x11 #xd4 #x01 #x05 #x02 #x02)
(llvm "v_add_f32_e64 v0, -v1, |v2|" #x00 #x02 #x03 #xd5 #x01 #x05 #x02 #x22)
(llvm "v_add_nc_u32_e64 v0, v1, 0x10000" #x00 #x00 #x25 #xd5 #x01 #xff #x01 #x02 #x00 #x00 #x01 #x00)
(llvm "v_add_co_u32 v0, s4, v1, v2" #x00 #x04 #x00 #xd7 #x01 #x05 #x02 #x02)
(llvm "v_mov_b32_dpp v0, v1 quad_perm:[0,1,2,3]" #xfa #x02 #x00 #x7e #x01 #xe4 #x00 #xff)
(llvm "v_mov_b32_dpp v0, v1 dpp8:[0,1,2,3,4,5,6,7]" #xe9 #x02 #x00 #x7e #x01 #x88 #xc6 #xfa)
(llvm "v_add_f32_e64_dpp v0, v1, v2 quad_perm:[0,1,2,3]" #x00 #x00 #x03 #xd5 #xfa #x04 #x02 #x00
      #x01 #xe4 #x00 #xff)
(llvm "v_add_f32_e64_dpp v0, v1, v2 dpp8:[0,1,2,3,4,5,6,7]" #x00 #x00 #x03 #xd5 #xe9 #x04 #x02 #x00
      #x01 #x88 #xc6 #xfa)
(llvm "v_cmp_lt_f32_e64_dpp s0, v1, v2 quad_perm:[0,1,2,3]" #x00 #x00 #x11 #xd4 #xfa #x04 #x02 #x00
      #x01 #xe4 #x00 #xff)
(llvm "v_fma_mix_f32_e64_dpp v0, v1, v2, v3 dpp8:[0,1,2,3,4,5,6,7]" #x00 #x00 #x20 #xcc #xe9 #x04 #x0e #x04
      #x01 #x88 #xc6 #xfa)
(llvm "v_pk_add_f16 v0, v1, 0x1234" #x00 #x40 #x0f #xcc #x01 #xff #x01 #x1a #x34 #x12 #x00 #x00)
(llvm "v_wmma_f32_16x16x16_f16 v[0:7], v[8:11], v[12:15], v[0:7]" #x00 #x40 #x40 #xcc #x08 #x19 #x02 #x1c)
(llvm "v_interp_p10_f32 v0, v1, v2, v3 wait_exp:1" #x00 #x01 #x00 #xcd #x01 #x05 #x0e #x04)
(llvm "v_interp_p2_f32 v0, v1, v2, v3" #x00 #x00 #x01 #xcd #x01 #x05 #x0e #x04)
(llvm "ds_param_load v0, attr1.x wait_va_vdst:2" #x00 #x04 #x02 #xce)
(llvm "ds_add_u32 v0, v1" #x00 #x00 #x00 #xd8 #x00 #x01 #x00 #x00)
(llvm "buffer_load_b32 v0, v1, s[4:7], null offen" #x7c #x00 #x05 #xc4 #x00 #x08 #x80 #x40 #x01 #x00 #x00 #x00)
(llvm "flat_load_b32 v0, v[1:2] offset:16" #x7c #x00 #x05 #xec #x00 #x00 #x00 #x00 #x01 #x10 #x00 #x00)
(llvm "scratch_load_b32 v0, v1, off offset:16" #x7c #x00 #x05 #xed #x00 #x00 #x02 #x00 #x01 #x10 #x00 #x00)
(llvm "global_load_b32 v0, v1, s[2:3] offset:16" #x02 #x00 #x05 #xee #x00 #x00 #x00 #x00 #x01 #x10 #x00 #x00)
(llvm "global_store_b32 v0, v1, s[2:3] offset:16" #x02 #x80 #x06 #xee #x00 #x00 #x80 #x00 #x00 #x10 #x00 #x00)
(llvm "image_load v[0:3], v4, s[8:15] dmask:0xf dim:1D" #x00 #x00 #xc0 #xd3 #x00 #x10 #x00 #x00 #x04 #x00 #x00 #x00)
(llvm "image_sample v[0:3], [v4, v5], s[8:15], s[16:19] dmask:0xf dim:2D" #x01 #xc0 #xc6 #xe7
      #x00 #x10 #x00 #x08 #x04 #x05 #x00 #x00)
(llvm "image_bvh_intersect_ray v[4:7], [v9, v10, v[11:13], v[14:16], v[17:19]], s[4:7]"
      #x10 #x40 #xc6 #xd3 #x04 #x08 #x00 #x11 #x09 #x0a #x0b #x0e)
(llvm "export mrt0, v0, v1, v2, v3 done" #x0f #x08 #x00 #xf8 #x00 #x01 #x02 #x03)

;; VOPD: the Y half by RDNA-DECODE, the X half by RDNA-VOPD-X
(defun vopd (text &rest bytes)
  (apply #'llvm text bytes)
  (let* ((lo (logior (nth 0 bytes) (ash (nth 1 bytes) 8) (ash (nth 2 bytes) 16) (ash (nth 3 bytes) 24)))
         (hi (logior (nth 4 bytes) (ash (nth 5 bytes) 8) (ash (nth 6 bytes) 16) (ash (nth 7 bytes) 24)))
         (x (rdna-vopd-x lo hi)))
    (format t "  X half: ~(~A~)~%" (if (< x 0) "?" (first (nth x (rdna-encodings)))))))

(vopd "v_dual_add_f32 v0, v1, v2 :: v_dual_mov_b32 v3, v4" #x01 #x05 #x10 #xc9 #x04 #x01 #x02 #x00)
(vopd "v_dual_mov_b32 v0, v1 :: v_dual_add_nc_u32 v3, v4, v5" #x01 #x01 #x20 #xca #x04 #x0b #x02 #x00)
(vopd "v_dual_fmaak_f32 v0, v1, v2, 0x3f800000 :: v_dual_mov_b32 v3, v4" #x01 #x05 #x50 #xc8 #x04 #x01 #x02 #x00
      #x00 #x00 #x80 #x3f)
(vopd "v_dual_mov_b32 v0, v1 :: v_dual_fmamk_f32 v3, v4, 0x3f800000, v5" #x01 #x01 #x04 #xca #x04 #x0b #x02 #x00
      #x00 #x00 #x80 #x3f)
(vopd "v_dual_add_f32 v0, 0x40490fdb, v2 :: v_dual_mov_b32 v3, v4" #xff #x04 #x10 #xc9 #x04 #x01 #x02 #x00
      #xdb #x0f #x49 #x40)
