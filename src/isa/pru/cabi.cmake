# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for TI PRU (little-endian ELF).
xspe_cabi_target(pru-elf
    ABI pru-elf
    ENDIAN little
    PREDEF __PRU__ 1 __pru__ 1)
