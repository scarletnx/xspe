# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Fairchild / Intergraph CLIPPER (little-endian data).
xspe_cabi_target(clipper-sysv
    ABI clipper-sysv
    ENDIAN little
    ELF OFF
    PREDEF __clipper__ 1 clipper 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(clipper-elf
    ABI clipper-sysv
    ENDIAN little
    PREDEF __clipper__ 1 clipper 1 __LITTLE_ENDIAN__ 1)
