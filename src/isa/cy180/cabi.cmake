# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for CDC Cyber 180 Virtual State (NOS/VE).
xspe_cabi_target(cy180-nosve
    ABI cy180-nosve
    DEFISA state.lisp
    PREDEF __cy180__ 1 __cyber180__ 1 __NOS_VE__ 1)
