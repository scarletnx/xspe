# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Tilera TILE-Gx (64-bit) and TILEPro (32-bit) System V (little-endian).
xspe_cabi_target(tilegx-sysv
    ABI tilegx-sysv
    DEFISA state.lisp
    PREDEF __tilegx__ 1 __tile__ 1 __LP64__ 1)

xspe_cabi_target(tilepro-sysv
    ABI tilepro-sysv
    DEFISA state.lisp
    PREDEF __tilepro__ 1 __tile__ 1)
