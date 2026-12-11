;;;; gfx1201.lisp - the RDNA model gfx1201: RDNA 4 (gfx12.0.1, Navi 48), from AMD's machine-readable specification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; RDNA 4's encodings and opcodes are gfx10/gfx11's mechanism with another
;;;; table (gen/fmt-rdna4.lisp, gen/rdna4.lisp, from amdgpu_isa_rdna4.xml of
;;;; [AMDMRISA] by tools/gcngen): VDSDIR and VDS replace LDSDIR and DS,
;;;; VBUFFER replaces MTBUF and MUBUF, VIMAGE and VSAMPLE replace MIMG (fixed
;;;; 96-bit with no NSA tail), VFLAT/VSCRATCH/VGLOBAL are 96-bit with SEG
;;;; folded into ENCODING, VEXPORT carries EXPORT directly, SOP2 adds the
;;;; literal-only S_FMAAK_F32 and S_FMAMK_F32, and NULL/M0 stay 124/125 as on
;;;; gfx11. :gfx 12 says so to the shared files.
;;;;
;;;; AMD's gfx1201 is Navi 48 (the Radeon RX 9070 / RX 9070 XT, PCI 1002:7550)
;;;; [LLVMAMDGPU]; Linux's amdgpu calls the family AMDGPU_FAMILY_GC_12_0_0,
;;;; 152 [LNXAMDGPU-UAPI]. No RDNA 4 guide is read yet (gen/sem-rdna4.lisp
;;;; does not exist).

(in-package :isa.rdna)

(defmodel gfx1201 :family rdna :isa rdna
  :doc "RDNA 4 (gfx12.0.1, Navi 48: Radeon RX 9070 / 9070 XT)"
  :gfx 12
  :features (:bvh :dot :wmma :vopd)
  :opcodes :rdna4
  :amdgpu-family 152
  :processor "gfx1201")
