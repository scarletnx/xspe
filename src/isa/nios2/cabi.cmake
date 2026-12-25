# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Altera / Intel Nios II.
xspe_cabi_target(nios2-elf
    ABI nios2-abi
    ENDIAN little
    PREDEF __nios2__ 1 __NIOS2__ 1 nios2 1 __LITTLE_ENDIAN__ 1)
