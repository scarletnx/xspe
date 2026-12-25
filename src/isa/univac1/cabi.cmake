# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for UNIVAC I (72-bit / 12-character word).
xspe_cabi_target(univac1-auto
    ABI univac1-auto
    DEFISA state.lisp
    PREDEF __univac1__ 1 __UNIVAC1__ 1)
