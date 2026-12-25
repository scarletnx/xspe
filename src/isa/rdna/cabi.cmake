# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for AMD RDNA (GFX9-GFX12) AMDGPU HSA and PAL (ELF EM_AMDGPU).
xspe_cabi_target(rdna-hsa
    ABI rdna-hsa
    DEFISA state.lisp
    PREDEF __AMDGPU__ 1 __AMDGCN__ 1 __RDNA__ 1 __HSA__ 1 __LP64__ 1)

xspe_cabi_target(rdna-pal
    ABI rdna-pal
    DEFISA state.lisp
    PREDEF __AMDGPU__ 1 __AMDGCN__ 1 __RDNA__ 1 __AMDPAL__ 1 __LP64__ 1)
