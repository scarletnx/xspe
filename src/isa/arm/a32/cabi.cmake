# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for 32-bit ARM (AAPCS32, little-endian).
xspe_cabi_target(arm-aapcs
    ABI aapcs32
    DEFISA state.lisp
    ORDER 4
    PREDEF __arm__ 1 __ARMEL__ 1)

xspe_cabi_target(arm-aapcs-hf
    ABI aapcs32-hf
    DEFISA state.lisp
    PREDEF __arm__ 1 __ARMEL__ 1 __ARM_PCS_VFP 1)

xspe_cabi_target(armeb-aapcs
    ABI aapcs32-be
    ENDIAN big
    PREDEF __arm__ 1 __ARMEB__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(arm-win32
    ABI aapcs32-win
    DEFISA state.lisp
    ELF OFF
    PREDEF _M_ARM 1 _WIN32 1 __arm__ 1)

xspe_cabi_target(arm-apcs
    ABI aapcs32-apcs
    DEFISA state.lisp
    PREDEF __arm__ 1 __ARMEL__ 1 __APCS_32__ 1)

xspe_cabi_target(arm-darwin
    ABI aapcs32-darwin
    DEFISA state.lisp
    ELF OFF
    PREDEF __arm__ 1 __ARMEL__ 1 __APPLE__ 1 __MACH__ 1)
