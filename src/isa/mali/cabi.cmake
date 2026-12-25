# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Arm Mali Valhall and Bifrost shader ISAs.
xspe_cabi_target(mali-valhall
    ABI mali-valhall
    DEFISA valhall.lisp
    ELF OFF
    PREDEF __mali__ 1 __MALI_VALHALL__ 1)

xspe_cabi_target(mali-bifrost
    ABI mali-bifrost
    DEFISA bifrost.lisp
    ELF OFF
    PREDEF __mali__ 1 __MALI_BIFROST__ 1)
