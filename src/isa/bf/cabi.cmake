# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for brainfuck.
xspe_cabi_target(bf-auto
    ABI bf-auto
    ENDIAN little
    PREDEF __bf__ 1)
