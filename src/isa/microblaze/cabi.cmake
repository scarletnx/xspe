# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Xilinx / AMD MicroBlaze (big-endian and little-endian).
xspe_cabi_target(microblaze-elf
    ABI microblaze-abi
    DEFISA state.lisp
    PREDEF __MICROBLAZE__ 1 __microblaze__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(microblazeel-elf
    ABI microblaze-abi
    ENDIAN little
    PREDEF __MICROBLAZE__ 1 __microblaze__ 1 __LITTLE_ENDIAN__ 1)
