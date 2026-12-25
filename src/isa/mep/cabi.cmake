# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Toshiba MeP (little-endian and big-endian).
xspe_cabi_target(mep-elf
    ABI mep-elf
    ENDIAN little
    PREDEF __mep__ 1 __MEP__ 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(mepbe-elf
    ABI mep-elf
    ENDIAN big
    PREDEF __mep__ 1 __MEP__ 1 __BIG_ENDIAN__ 1)
