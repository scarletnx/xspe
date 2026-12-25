# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Android Dalvik bytecode (DEX 039).
xspe_cabi_target(dex-dalvik
    ABI dex-dalvik
    DEFISA state.lisp
    ELF OFF
    PREDEF __dalvik__ 1 __DEX__ 1)
