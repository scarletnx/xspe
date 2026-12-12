;;;; gfx1031.lisp - the RDNA model gfx1031: discrete RDNA 2 Navi 2x (AMDGPU_FAMILY_NV, 143).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Discrete RDNA 2 (gfx10.3) GPUs: Navi 21 (gfx1030, Radeon RX 6800/6900),
;;;; Navi 22 (gfx1031, Radeon RX 6700/6700 XT/6750 XT, PCI 1002:73DF), Navi 23
;;;; (gfx1032, Radeon RX 6600/6650 XT) and Navi 24 (gfx1034, Radeon RX
;;;; 6400/6500 XT). They share RDNA 2's instruction set (gen/rdna2.lisp and
;;;; add/atc.lisp, as gfx1030) and Linux's amdgpu family AMDGPU_FAMILY_NV, 143
;;;; [LNXAMDGPU-UAPI]; LLVM's Navi 22 processor is gfx1031 [LLVMAMDGPU].
;;;;
;;;; :amdgpu-family 143 lets kmd.lisp's AMDGPU-OPEN select a discrete RDNA 2
;;;; render node on systems without an integrated RDNA 2 GPU (where
;;;; XSPE_GPU_MODEL=native picks this model from sysfs, src/isa/rdna/files.cmake).

(in-package :isa.rdna)

(defmodel gfx1031 :family rdna :isa rdna
  :doc "RDNA 2 (gfx10.3, Navi 21/22/23/24 discrete: AMDGPU_FAMILY_NV)"
  :features (:bvh :dot :image-msaa-load :global-addtid :atomic-csub :fma-legacy)
  :opcodes :rdna2
  :opcodes-add (:atc)
  :vgpr-granule-wave64 8
  :amdgpu-family 143
  :processor "gfx1031")
