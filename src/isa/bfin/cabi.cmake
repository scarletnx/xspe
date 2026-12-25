# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Analog Devices Blackfin.
xspe_cabi_target(bfin-elf
    ABI bfin-elf
    DEFISA state.lisp
    PREDEF __bfin__ 1 __BFIN__ 1 __ADSPBLACKFIN__ 1)

xspe_cabi_target(bfin-fdpic
    ABI bfin-fdpic
    DEFISA state.lisp
    PREDEF __bfin__ 1 __BFIN__ 1 __FDPIC__ 1)
