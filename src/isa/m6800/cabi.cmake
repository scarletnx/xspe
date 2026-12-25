# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Motorola MC6800 / MC6801 / MC6803.
xspe_cabi_target(m6800-cabi
    ABI m6800-cabi
    DEFISA state.lisp
    PREDEF __m6800__ 1 __MC6800__ 1)
