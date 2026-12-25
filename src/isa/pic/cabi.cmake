# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Microchip PIC 14-bit (XC8 and SDCC pic14).
xspe_cabi_target(pic-xc8
    ABI pic-xc8
    ENDIAN little
    PREDEF __XC8 1 __PICC__ 1 __pic14__ 1)

xspe_cabi_target(pic-sdcc
    ABI pic-sdcc
    ENDIAN little
    PREDEF __SDCC_pic14 1 __pic14__ 1)
