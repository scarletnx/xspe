# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Malbolge (classic 10-trit and Unshackled 64-bit).
xspe_cabi_target(malbolge-auto
    ABI malbolge-auto
    ENDIAN little
    PREDEF __malbolge__ 1)

xspe_cabi_target(malbolge64-auto
    ABI malbolge64-auto
    ENDIAN little
    PREDEF __malbolge__ 1 __malbolge_unshackled__ 1)
