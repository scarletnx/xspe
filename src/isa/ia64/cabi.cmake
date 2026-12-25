# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Intel Itanium (IA-64).
xspe_cabi_target(ia64-sysv
    ABI ia64-sysv
    DEFISA state.lisp
    PREDEF __ia64__ 1 __ia64 1 __itanium__ 1 __LP64__ 1 _LP64 1)

xspe_cabi_target(ia64-win64
    ABI ia64-win64
    DEFISA state.lisp
    ELF OFF
    PREDEF _M_IA64 1 _WIN64 1 _WIN32 1)

xspe_cabi_target(ia64-hpux-ilp32
    ABI ia64-hpux-ilp32
    ENDIAN big
    PREDEF __ia64__ 1 __hpux 1 _ILP32 1 __BIG_ENDIAN__ 1)
