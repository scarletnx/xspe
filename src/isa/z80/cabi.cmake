# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Zilog Z80 (SDCC __sdcccall(1), legacy __sdcccall(0), and z88dk sccz80).
xspe_cabi_target(z80-sdcc
    ABI z80-sdcc
    DEFISA state.lisp
    PREDEF __SDCC_z80 1 __Z80__ 1)

xspe_cabi_target(z80-sdcc0
    ABI z80-sdcc0
    DEFISA state.lisp
    PREDEF __SDCC_z80 1 __Z80__ 1 __SDCC_CALL0__ 1)

xspe_cabi_target(z80-sccz80
    ABI z80-sccz80
    DEFISA state.lisp
    PREDEF __SCCZ80 1 __Z80__ 1)
