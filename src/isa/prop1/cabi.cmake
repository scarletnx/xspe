# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Parallax Propeller 1 (P8X32A).
xspe_cabi_target(prop1-auto
    ABI prop1-auto
    DEFISA state.lisp
    PREDEF __propeller__ 1 __PROPELLER__ 1)
