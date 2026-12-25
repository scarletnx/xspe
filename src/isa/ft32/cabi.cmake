# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for FTDI FT32.
xspe_cabi_target(ft32-elf
    ABI ft32-elf
    ENDIAN little
    PREDEF __FT32__ 1 __ft32__ 1 __LITTLE_ENDIAN__ 1)
