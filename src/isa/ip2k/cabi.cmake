# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Ubicom IP2K (IP2022, ip2k-gcc).
xspe_cabi_target(ip2k-gcc
    ABI ip2k-gcc
    ENDIAN big
    PREDEF __IP2K__ 1 __ip2k__ 1)
