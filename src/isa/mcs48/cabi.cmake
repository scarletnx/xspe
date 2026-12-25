# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Intel MCS-48 (8048/8049).
xspe_cabi_target(mcs48-cabi
    ABI mcs48-cabi
    DEFISA state.lisp
    PREDEF __MCS48__ 1 __i8048__ 1)
