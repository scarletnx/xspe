# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Adobe Flash ActionScript 3 (AVM2 / ABC).
xspe_cabi_target(avm2-abc
    ABI avm2-abc
    DEFISA state.lisp
    ELF OFF
    PREDEF __avm2__ 1 __AVM2__ 1 __FLASH__ 1)
