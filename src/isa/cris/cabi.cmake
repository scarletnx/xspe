# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Axis CRIS (v32 and v10).
xspe_cabi_target(cris-elf
    ABI cris-elf
    DEFISA state.lisp
    PREDEF __cris__ 1 __CRIS__ 1 __CRIS_arch_version 32)

xspe_cabi_target(crisv10-elf
    ABI crisv10-elf
    DEFISA state.lisp
    PREDEF __cris__ 1 __CRIS__ 1 __CRIS_arch_version 10)
