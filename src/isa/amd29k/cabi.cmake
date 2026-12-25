# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for AMD Am29000 (Am29k).
xspe_cabi_target(amd29k-elf
    ABI amd29k-abi
    DEFISA model/am29000.lisp
    PREDEF __a29k__ 1 _AM29K 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(amd29k-coff
    ABI amd29k-abi
    DEFISA model/am29000.lisp
    ELF OFF
    PREDEF __a29k__ 1 _AM29K 1 __BIG_ENDIAN__ 1)
