# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Adobe Flash ActionScript 1/2 (AVM1 / SWF).
xspe_cabi_target(avm1-swf
    ABI avm1-swf
    DEFISA state.lisp
    ELF OFF
    PREDEF __avm1__ 1 __FLASH__ 1)
