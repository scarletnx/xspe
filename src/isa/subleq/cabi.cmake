# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for SUBLEQ (64-bit, 32-bit, and 16-bit models).
xspe_cabi_target(subleq64-auto
    ABI subleq64-auto
    ENDIAN little
    PREDEF __subleq__ 1 __subleq64__ 1)

xspe_cabi_target(subleq32-auto
    ABI subleq32-auto
    ENDIAN little
    PREDEF __subleq__ 1 __subleq32__ 1)

xspe_cabi_target(subleq16-auto
    ABI subleq16-auto
    ENDIAN little
    PREDEF __subleq__ 1 __subleq16__ 1)
