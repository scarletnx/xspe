# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for SuperH ELF (little-endian SH-4).
xspe_cabi_target(sh-elf
    ABI sh-elf
    DEFISA model/sh4.lisp
    PREDEF __sh__ 1 __SH4__ 1)

xspe_cabi_target(sh4-elf-be
    ABI sh4-elf-be
    ENDIAN big
    PREDEF __sh__ 1 __SH4__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(sh2-elf-be
    ABI sh2-elf-be
    DEFISA model/sh2.lisp
    PREDEF __sh__ 1 __SH2__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(sh2a-elf-be
    ABI sh2a-elf-be
    ENDIAN big
    PREDEF __sh__ 1 __SH2A__ 1 __BIG_ENDIAN__ 1)
