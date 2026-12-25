# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for AMD GCN (gfx7) AMDGPU HSA and PAL (ELF EM_AMDGPU).
xspe_cabi_target(gcn-hsa
    ABI gcn-hsa
    ENDIAN little
    PREDEF __AMDGPU__ 1 __AMDGCN__ 1 __GCN__ 1 __HSA__ 1 __LP64__ 1)

xspe_cabi_target(gcn-pal
    ABI gcn-pal
    ENDIAN little
    PREDEF __AMDGPU__ 1 __AMDGCN__ 1 __GCN__ 1 __AMDPAL__ 1 __LP64__ 1)
