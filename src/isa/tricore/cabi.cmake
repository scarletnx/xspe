# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Infineon TriCore EABI (little-endian ELF). The two macros are GCC's TriCore port's
# *(unverified: from memory)*; [TCEABI] names none.
xspe_cabi_target(tricore-eabi
    ABI tricore-eabi
    ENDIAN little
    PREDEF __TRICORE__ 1 __tricore__ 1)
