# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Motorola MC6809 (gcc6809 and CMOC).
xspe_cabi_target(m6809-gcc
    ABI m6809-gcc
    DEFISA state.lisp
    PREDEF __m6809__ 1 __MC6809__ 1)

xspe_cabi_target(m6809-cmoc
    ABI m6809-cmoc
    DEFISA state.lisp
    PREDEF __m6809__ 1 __MC6809__ 1 _CMOC_VERSION_ 1)
