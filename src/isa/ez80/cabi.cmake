# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Zilog eZ80 (24-bit ADL mode and 16-bit SDCC Z80 mode).
xspe_cabi_target(ez80-adl
    ABI ez80-adl
    DEFISA state.lisp
    PREDEF __eZ80__ 1 __EZ80__ 1 __ADL__ 1)

xspe_cabi_target(ez80-sdcc
    ABI ez80-sdcc
    DEFISA state.lisp
    PREDEF __eZ80__ 1 __EZ80__ 1 __SDCC_ez80_z80 1)
