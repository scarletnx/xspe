# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Mitsubishi / Renesas M32R (big-endian and little-endian).
xspe_cabi_target(m32r-elf
    ABI m32r-elf
    DEFISA state.lisp
    PREDEF __m32r__ 1 __M32R__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(m32rle-elf
    ABI m32r-elf
    ENDIAN little
    PREDEF __m32r__ 1 __M32R__ 1 __LITTLE_ENDIAN__ 1)
