# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for .NET CIL (ECMA-335, 32-bit and 64-bit native int).
xspe_cabi_target(cil32-ecma335
    ABI cil32-ecma335
    ENDIAN little
    ELF OFF
    PREDEF __cil__ 1 __CIL__ 1 __ILP32__ 1)

xspe_cabi_target(cil64-ecma335
    ABI cil64-ecma335
    ENDIAN little
    ELF OFF
    PREDEF __cil__ 1 __CIL__ 1 __LP64__ 1)
