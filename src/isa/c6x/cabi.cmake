# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Texas Instruments TMS320C6000 (C6x). The predefined names are GCC's
# (gcc/config/c6x/c6x.h, TARGET_CPU_CPP_BUILTINS); __TI_EABI__ is of TI's compiler
# *(unverified: from memory)*.
xspe_cabi_target(tic6x-eabi
    ABI c6x-eabi
    DEFISA model/c64x.lisp
    PREDEF __TMS320C6X__ 1 _TMS320C6X 1 _TMS320C6400 1 _LITTLE_ENDIAN 1 __TI_EABI__ 1)

xspe_cabi_target(tic6xeb-eabi
    ABI c6x-eabi
    ENDIAN big
    PREDEF __TMS320C6X__ 1 _TMS320C6X 1 _TMS320C6400 1 _BIG_ENDIAN 1 __TI_EABI__ 1)

xspe_cabi_target(tic6x-coff
    ABI c6x-coff
    DEFISA model/c64x.lisp
    ELF OFF
    PREDEF __TMS320C6X__ 1 _TMS320C6X 1 _TMS320C6400 1 _LITTLE_ENDIAN 1)
