# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for OpenRISC 1000 (OR1K, big-endian and little-endian).
xspe_cabi_target(or1k-elf
    ABI or1k-elf
    DEFISA state.lisp
    PREDEF __or1k__ 1 __OR1K__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(or1kle-elf
    ABI or1k-elf
    ENDIAN little
    PREDEF __or1k__ 1 __OR1K__ 1 __LITTLE_ENDIAN__ 1)
