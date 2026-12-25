# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Uxn / Varvara (big-endian 16-bit stack machine).
xspe_cabi_target(uxn-auto
    ABI uxn-auto
    ENDIAN big
    PREDEF __uxn__ 1 __varvara__ 1)
