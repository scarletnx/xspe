# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Andes NDS32 (little-endian and big-endian); the
# predefines are nds32_cpu_cpp_builtins' of GCC 15.1.0 ([GCC-NDS32]).
xspe_cabi_target(nds32le-elf
    ABI nds32-elf
    ENDIAN little
    PREDEF __nds32__ 1 __NDS32__ 1 __NDS32_EL__ 1 __NDS32_ISA_V3__ 1 __NDS32_ABI_2__ 1 __NDS32_ABI_2 1)

xspe_cabi_target(nds32le-hf
    ABI nds32-hf
    ENDIAN little
    PREDEF __nds32__ 1 __NDS32__ 1 __NDS32_EL__ 1 __NDS32_ISA_V3__ 1
           __NDS32_ABI_2FP_PLUS__ 1 __NDS32_ABI_2FP_PLUS 1 __NDS32_EXT_FPU_SP__ 1 __NDS32_EXT_FPU_DP__ 1)

xspe_cabi_target(nds32be-elf
    ABI nds32-elf
    ENDIAN big
    PREDEF __nds32__ 1 __NDS32__ 1 __NDS32_EB__ 1 __big_endian__ 1 __NDS32_ISA_V3__ 1 __NDS32_ABI_2__ 1 __NDS32_ABI_2 1)
