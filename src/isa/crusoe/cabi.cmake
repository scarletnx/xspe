# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Transmeta Crusoe VLIW (automatic ABI).
xspe_cabi_target(crusoe-auto
    ABI crusoe-auto
    DEFISA state.lisp
    PREDEF __crusoe__ 1 __LITTLE_ENDIAN__ 1)
