# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Sharp SM83 (Game Boy CPU, SDCC __sdcccall(1) and legacy __sdcccall(0)).
xspe_cabi_target(sm83-sdcc
    ABI sm83-sdcc
    DEFISA state.lisp
    PREDEF __SDCC_sm83 1 __SM83__ 1)

xspe_cabi_target(sm83-sdcc0
    ABI sm83-sdcc0
    DEFISA state.lisp
    PREDEF __SDCC_sm83 1 __SM83__ 1 __SDCC_CALL0__ 1)
