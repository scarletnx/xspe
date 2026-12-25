# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for CDC 60-bit central processors (CDC 6600 / 7600 / Cyber 170).
xspe_cabi_target(cdc60-cabi
    ABI cdc60-cabi
    ENDIAN big
    PREDEF __cdc60__ 1 __cdc6600__ 1 __cyber170__ 1)
