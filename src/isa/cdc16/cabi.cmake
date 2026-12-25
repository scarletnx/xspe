# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for CDC 16-bit line (CDC 1700 / Cyber 18).
xspe_cabi_target(cdc16-auto
    ABI cdc16-auto
    ENDIAN big
    PREDEF __cdc16__ 1 __cdc1700__ 1)
