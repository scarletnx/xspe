# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Texas Instruments TMS320C6000 (C6x).
xspe_cabi_target(tic6x-eabi
    ABI c6x-eabi
    DEFISA model/c64x.lisp
    PREDEF __TMS320C6X__ 1 _TMS320C6X 1 __TI_EABI__ 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(tic6xeb-eabi
    ABI c6x-eabi
    ENDIAN big
    PREDEF __TMS320C6X__ 1 _TMS320C6X 1 __TI_EABI__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(tic6x-coff
    ABI c6x-coff
    DEFISA model/c64x.lisp
    ELF OFF
    PREDEF __TMS320C6X__ 1 _TMS320C6X 1 __LITTLE_ENDIAN__ 1)
