# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for National Semiconductor NS32000 (NS32k / NS32532).
xspe_cabi_target(ns32k-bsd
    ABI ns32k-bsd
    DEFISA model/ns32532.lisp
    ELF OFF
    PREDEF __ns32k__ 1 __ns32000__ 1 ns32000 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(ns32k-elf
    ABI ns32k-bsd
    DEFISA model/ns32532.lisp
    PREDEF __ns32k__ 1 __ns32000__ 1 ns32000 1 __LITTLE_ENDIAN__ 1)
