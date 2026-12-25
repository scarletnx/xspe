# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for HP PA-RISC (32-bit and 64-bit).
xspe_cabi_target(hppa32-sysv
    ABI hppa32-sysv
    DEFISA model/hppa32.lisp
    PREDEF __hppa__ 1 __hppa 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(hppa64-sysv
    ABI hppa64-sysv
    DEFISA model/hppa64.lisp
    PREDEF __hppa__ 1 __hppa 1 __LP64__ 1 _LP64 1 __BIG_ENDIAN__ 1)
