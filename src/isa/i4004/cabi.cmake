# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Intel 4004 (MCS-4).
xspe_cabi_target(i4004-auto
    ABI i4004-auto
    DEFISA model/i4004.lisp
    PREDEF __i4004__ 1 __MCS4__ 1)
