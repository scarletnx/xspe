# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for NVIDIA CUDA PTX (64-bit and 32-bit NVPTX).
xspe_cabi_target(cuda-ptx64
    ABI cuda-ptx64
    DEFISA exec.lisp
    ELF OFF
    PREDEF __NVPTX__ 1 __PTX__ 1 __CUDA_ARCH__ 890 __LP64__ 1)

xspe_cabi_target(cuda-ptx32
    ABI cuda-ptx32
    DEFISA exec.lisp
    ELF OFF
    PREDEF __NVPTX__ 1 __PTX__ 1 __CUDA_ARCH__ 890 __ILP32__ 1)
