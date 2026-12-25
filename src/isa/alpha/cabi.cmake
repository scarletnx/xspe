# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for DEC/Compaq Alpha AXP.
xspe_cabi_target(alpha-sysv
    ABI alpha-sysv
    DEFISA model/ev6.lisp
    PREDEF __alpha__ 1 __alpha 1 __LP64__ 1 _LP64 1)

xspe_cabi_target(alpha-osf
    ABI alpha-osf
    DEFISA model/ev6.lisp
    ELF OFF
    PREDEF __alpha__ 1 __alpha 1 __osf__ 1 __digital__ 1 __LP64__ 1)

xspe_cabi_target(alpha-winnt
    ABI alpha-winnt
    DEFISA model/ev6.lisp
    ELF OFF
    PREDEF _M_ALPHA 1 _WIN32 1)
