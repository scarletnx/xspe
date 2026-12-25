# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Intel IXP2400/IXP2800 Microengine v2.
xspe_cabi_target(ixp-mec
    ABI ixp-mec
    ENDIAN big
    PREDEF __ixp__ 1 __IXP2400__ 1 __MICROENGINE__ 1)
