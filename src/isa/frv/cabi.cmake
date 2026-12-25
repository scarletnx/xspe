# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Fujitsu FR-V.
xspe_cabi_target(frv-elf
    ABI frv-elf
    DEFISA state.lisp
    PREDEF __frv__ 1 __FRV__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(frv-fdpic
    ABI frv-fdpic
    DEFISA state.lisp
    PREDEF __frv__ 1 __FRV__ 1 __FRV_FDPIC__ 1 __BIG_ENDIAN__ 1)
