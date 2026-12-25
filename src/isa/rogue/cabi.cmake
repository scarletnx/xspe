# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for PowerVR Rogue USC shader ISA.
xspe_cabi_target(rogue-usc
    ABI rogue-usc
    ENDIAN little
    ELF OFF
    PREDEF __rogue__ 1 __POWERVR__ 1)
