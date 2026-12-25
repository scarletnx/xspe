# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for NEC V810 and V850 (little-endian ELF).
xspe_cabi_target(v810-elf
    ABI v810-elf
    DEFISA state.lisp
    PREDEF __v810__ 1)

xspe_cabi_target(v850-elf
    ABI v850-elf
    DEFISA state.lisp
    PREDEF __v850__ 1 __v850 1)
