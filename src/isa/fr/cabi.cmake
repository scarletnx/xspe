# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Fujitsu FR / FR30 / FR60.
xspe_cabi_target(fr-elf
    ABI fr-elf
    ENDIAN big
    PREDEF __fr30__ 1 __FR60__ 1 __BIG_ENDIAN__ 1)
