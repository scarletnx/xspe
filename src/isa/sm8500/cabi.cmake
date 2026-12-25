# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Sharp SM8500 / SM8521.
xspe_cabi_target(sm8500-auto
    ABI sm8500-auto
    DEFISA state.lisp
    PREDEF __sm8500__ 1 __SM8521__ 1)
