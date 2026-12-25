# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for CEVA-X and CEVA XpertTeak DSPs (little-endian).
xspe_cabi_target(cevax-eabi
    ABI cevax-eabi
    ENDIAN little
    PREDEF __cevax__ 1 __ceva__ 1)

xspe_cabi_target(ceva-teak
    ABI ceva-teak
    ENDIAN little
    PREDEF __ceva__ 1 __teak__ 1)
