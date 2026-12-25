# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for CDC Cyber 200 / Model 205 (VSOS).
xspe_cabi_target(cy200-vsos
    ABI cy200-vsos
    DEFISA state.lisp
    PREDEF __cy200__ 1 __cyber205__ 1)
