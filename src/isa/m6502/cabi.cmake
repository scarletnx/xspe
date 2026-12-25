# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for MOS 6502 (llvm-mos, cc65) and W65C816 (24-bit native C ABI).
xspe_cabi_target(m6502-llvmmos
    ABI m6502-llvmmos
    ENDIAN little
    PREDEF __mos__ 1 __6502__ 1)

xspe_cabi_target(m6502-cc65
    ABI m6502-cc65
    ENDIAN little
    PREDEF __CC65__ 1 __6502__ 1)

xspe_cabi_target(m65816-cabi
    ABI m65816-cabi
    ENDIAN little
    PREDEF __65816__ 1 __W65C816__ 1)
