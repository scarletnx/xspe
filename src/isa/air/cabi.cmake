# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Apple Metal IR (AIR 2.9, air64).
xspe_cabi_target(air64-metal
    ABI air64-metal
    DEFISA definsn.lisp
    ELF OFF
    PREDEF __AIR__ 1 __METAL_VERSION__ 320 __APPLE__ 1)
