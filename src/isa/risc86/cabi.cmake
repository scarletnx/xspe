# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for AMD Zen RISC86 microcode (little-endian, automatic ABI).
xspe_cabi_target(risc86
    ABI risc86-auto
    DEFISA state.lisp
    PREDEF __risc86__ 1)
