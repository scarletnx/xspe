# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for C-SKY / T-Head (ABIv2 and ABIv1). The names ABIv2
# predefines are GCC's (gcc/config/csky/csky.cc, csky_cpu_cpp_builtins).
xspe_cabi_target(csky-abiv2
    ABI csky-abiv2
    DEFISA model/ck803.lisp
    PREDEF __csky__ 2 __CSKY__ 2 __ckcore__ 2 __CSKYABI__ 2 __CSKYABIV2__ 1 __cskyLE__ 1 __csky_soft_float__ 1)

xspe_cabi_target(csky-abiv2-hf
    ABI csky-abiv2-hf
    DEFISA model/ck810.lisp
    PREDEF __csky__ 2 __CSKY__ 2 __ckcore__ 2 __CSKYABI__ 2 __CSKYABIV2__ 1 __cskyLE__ 1 __csky_hard_float__ 1
        __csky_hard_float_abi__ 1 __csky_fpuv2__ 1)

xspe_cabi_target(csky-abiv1
    ABI csky-abiv1
    DEFISA model/ck610.lisp
    PREDEF __csky__ 1 __CSKY__ 1 __CSKYABIV1__ 1 __cskyLE__ 1)

xspe_cabi_target(cskyeb-abiv2
    ABI csky-abiv2
    ENDIAN big
    PREDEF __csky__ 2 __CSKY__ 2 __ckcore__ 2 __CSKYABI__ 2 __CSKYABIV2__ 1 __cskyBE__ 1 __csky_soft_float__ 1)

xspe_cabi_target(cskyeb-abiv1
    ABI csky-abiv1
    ENDIAN big
    PREDEF __csky__ 1 __CSKY__ 1 __CSKYABIV1__ 1 __cskyBE__ 1)
