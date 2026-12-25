# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for AArch64 (AAPCS64).
xspe_cabi_target(aarch64-aapcs
    ABI aapcs64
    DEFISA state.lisp
    HOST_MACRO __aarch64__
    ORDER 2
    PREDEF __aarch64__ 1)

xspe_cabi_target(aarch64-darwin
    ABI aapcs64
    DEFISA state.lisp
    ELF OFF
    PREDEF __aarch64__ 1 __arm64__ 1 __APPLE__ 1 __MACH__ 1)

xspe_cabi_target(aarch64-win64
    ABI aapcs64-win64
    DEFISA state.lisp
    ELF OFF
    PREDEF __aarch64__ 1 _M_ARM64 1 _WIN64 1 _WIN32 1)

xspe_cabi_target(aarch64-ilp32
    ABI aapcs64-ilp32
    DEFISA state.lisp
    PREDEF __aarch64__ 1 _ILP32 1 __ILP32__ 1)

xspe_cabi_target(aarch64be-aapcs
    ABI aapcs64-be
    ENDIAN big
    PREDEF __aarch64__ 1 __AARCH64EB__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(aarch64-apple
    ABI aapcs64-darwin
    DEFISA state.lisp
    ELF OFF
    PREDEF __aarch64__ 1 __arm64__ 1 __APPLE__ 1 __MACH__ 1)
