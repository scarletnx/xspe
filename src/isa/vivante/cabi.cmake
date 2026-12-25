# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Vivante GCxxx unified shader ISA.
xspe_cabi_target(vivante-gc
    ABI vivante-gc
    ENDIAN little
    ELF OFF
    PREDEF __vivante__ 1 __ETNAVIV__ 1)
