# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for the GameCube / Wii / Wii U DSP (big-endian, automatic ABI).
xspe_cabi_target(gcdsp
    ABI gcdsp-auto
    DEFISA state.lisp
    PREDEF __gcdsp__ 1 __BIG_ENDIAN__ 1)
