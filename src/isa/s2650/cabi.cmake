# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Signetics 2650.
xspe_cabi_target(s2650-auto
    ABI s2650-auto
    DEFISA state.lisp
    PREDEF __s2650__ 1 __SIGNETICS_2650__ 1)
