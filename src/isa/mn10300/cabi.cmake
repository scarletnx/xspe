# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Matsushita / Panasonic MN10300 and AM33 (little-endian data).
xspe_cabi_target(mn10300-elf
    ABI mn10300-elf
    ENDIAN little
    PREDEF __mn10300__ 1 __MN10300__ 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(am33-linux
    ABI am33-linux
    ENDIAN little
    PREDEF __mn10300__ 1 __MN10300__ 1 __AM33__ 2 __LITTLE_ENDIAN__ 1)
