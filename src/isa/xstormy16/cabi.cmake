# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Sanyo Xstormy16 (little-endian ELF).
xspe_cabi_target(xstormy16-elf
    ABI xstormy16-elf
    ENDIAN little
    PREDEF __xstormy16__ 1)
