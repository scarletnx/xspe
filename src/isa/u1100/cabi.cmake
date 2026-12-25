# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for UNIVAC 1100 / 1108 / Unisys 2200 (36-bit, 9-bit char).
xspe_cabi_target(u1100-auto
    ABI u1100-auto
    ENDIAN big
    PREDEF __u1100__ 1 __univac1100__ 1)
