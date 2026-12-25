# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Fairchild F8 (3850).
xspe_cabi_target(f8-auto
    ABI f8-auto
    ENDIAN big
    PREDEF __f8__ 1 __F3850__ 1)
