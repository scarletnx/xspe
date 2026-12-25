# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for National Semiconductor CompactRISC CRX.
xspe_cabi_target(crx-elf
    ABI crx-elf
    ENDIAN little
    PREDEF __CRX__ 1 __crx__ 1 __LITTLE_ENDIAN__ 1)
