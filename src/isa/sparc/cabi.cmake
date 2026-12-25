# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for 32-bit SPARC V8 and 64-bit SPARC V9 System V (big-endian).
xspe_cabi_target(sparc-sysv
    ABI sparc-sysv
    DEFISA state.lisp
    PREDEF __sparc__ 1 __sparc 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(sparc64-sysv
    ABI sparc64-sysv
    DEFISA state.lisp
    PREDEF __sparc__ 1 __sparc 1 __sparcv9 1 __sparc_v9__ 1 __arch64__ 1 __BIG_ENDIAN__ 1)
