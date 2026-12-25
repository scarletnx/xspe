# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for CDC 48-bit (1604/3600) and 24-bit (3300) mainframes.
xspe_cabi_target(cdc48-auto
    ABI cdc48-auto
    ENDIAN big
    PREDEF __cdc48__ 1 __cdc1604__ 1)

xspe_cabi_target(cdc24-auto
    ABI cdc24-auto
    ENDIAN big
    PREDEF __cdc24__ 1 __cdc3300__ 1)
