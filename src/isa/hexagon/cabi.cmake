# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Qualcomm Hexagon DSP.
xspe_cabi_target(hexagon-sysv
    ABI hexagon-sysv
    DEFISA model.lisp
    PREDEF __hexagon__ 1 __HEXAGON_ARCH__ 73 __LITTLE_ENDIAN__ 1)
