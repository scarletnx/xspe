# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for CDC 12-bit line (CDC 160 / 160-A / 6000 PP).
xspe_cabi_target(cdc12-auto
    ABI cdc12-auto
    ENDIAN big
    PREDEF __cdc12__ 1 __cdc160__ 1)
