# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Motorola 680x0 System V (SVR4).
xspe_cabi_target(m68k-sysv
    ABI m68k-sysv
    DEFISA model/m68000.lisp
    PREDEF __m68k__ 1 __mc68000__ 1)

xspe_cabi_target(m68k-elf
    ABI m68k-elf
    DEFISA model/m68020.lisp
    PREDEF __m68k__ 1 __mc68020__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(m68k-macos
    ABI m68k-macos
    DEFISA model/m68000.lisp
    ELF OFF
    PREDEF __m68k__ 1 __mc68000__ 1 macintosh 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(m68k-amiga
    ABI m68k-amiga
    DEFISA model/m68000.lisp
    ELF OFF
    PREDEF __m68k__ 1 __mc68000__ 1 AMIGA 1 __amigaos__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(coldfire-elf
    ABI coldfire-elf
    DEFISA model/cfv2.lisp
    PREDEF __m68k__ 1 __mcoldfire__ 1 __BIG_ENDIAN__ 1)
