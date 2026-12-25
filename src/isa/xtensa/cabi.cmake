# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Cadence Tensilica Xtensa Windowed and Call0 ABIs (little-endian).
xspe_cabi_target(xtensa-windowed
    ABI xtensa-windowed
    DEFISA model/de233.lisp
    PREDEF __xtensa__ 1 __XTENSA__ 1 __XTENSA_WINDOWED_ABI__ 1 __XTENSA_EL__ 1)

xspe_cabi_target(xtensa-call0
    ABI xtensa-call0
    DEFISA model/lx106.lisp
    PREDEF __xtensa__ 1 __XTENSA__ 1 __XTENSA_CALL0_ABI__ 1 __XTENSA_EL__ 1)
