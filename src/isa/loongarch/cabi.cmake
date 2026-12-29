# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for LoongArch (64-bit LP64D/F/S and 32-bit ILP32D/F/S). The macros: [LATC] "C/C++ Preprocessor Built-in Macro Definitions".
xspe_cabi_target(loongarch64-lp64d
    ABI loongarch64-lp64d
    DEFISA state.lisp
    PREDEF __loongarch__ 1 __loongarch64 1 __loongarch_lp64 1 __loongarch_grlen 64 __loongarch_frlen 64 __loongarch_hard_float 1 __loongarch_double_float 1)

xspe_cabi_target(loongarch64-lp64f
    ABI loongarch64-lp64f
    DEFISA state.lisp
    PREDEF __loongarch__ 1 __loongarch64 1 __loongarch_lp64 1 __loongarch_grlen 64 __loongarch_frlen 32 __loongarch_hard_float 1 __loongarch_single_float 1)

xspe_cabi_target(loongarch64-lp64s
    ABI loongarch64-lp64s
    DEFISA state.lisp
    PREDEF __loongarch__ 1 __loongarch64 1 __loongarch_lp64 1 __loongarch_grlen 64 __loongarch_frlen 0 __loongarch_soft_float 1)

xspe_cabi_target(loongarch32-ilp32d
    ABI loongarch32-ilp32d
    DEFISA state.lisp
    PREDEF __loongarch__ 1 __loongarch_ilp32 1 __loongarch_grlen 32 __loongarch_frlen 64 __loongarch_hard_float 1 __loongarch_double_float 1)

xspe_cabi_target(loongarch32-ilp32f
    ABI loongarch32-ilp32f
    DEFISA state.lisp
    PREDEF __loongarch__ 1 __loongarch_ilp32 1 __loongarch_grlen 32 __loongarch_frlen 32 __loongarch_hard_float 1 __loongarch_single_float 1)

xspe_cabi_target(loongarch32-ilp32s
    ABI loongarch32-ilp32s
    DEFISA state.lisp
    PREDEF __loongarch__ 1 __loongarch_ilp32 1 __loongarch_grlen 32 __loongarch_frlen 0 __loongarch_soft_float 1)
