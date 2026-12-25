# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Synopsys ARCv2 / ARCompact.
xspe_cabi_target(arc-elf
    ABI arc-elf
    DEFISA state.lisp
    PREDEF __arc__ 1 __ARC700__ 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(arceb-elf
    ABI arc-elf
    ENDIAN big
    PREDEF __arc__ 1 __ARC700__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(arc-rf16
    ABI arc-rf16
    DEFISA state.lisp
    PREDEF __arc__ 1 __ARC_RF16__ 1 __LITTLE_ENDIAN__ 1)
