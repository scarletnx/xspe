# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Sunplus S+core (little-endian ELF).
xspe_cabi_target(score-elf
    ABI score-elf
    DEFISA state.lisp
    PREDEF __score__ 1 __SCORE__ 1)
