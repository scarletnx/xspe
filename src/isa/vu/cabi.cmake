# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for PlayStation 2 VU micro mode (little-endian, automatic ABI).
xspe_cabi_target(vu
    ABI vu-auto
    DEFISA micro.lisp
    PREDEF __ps2_vu__ 1 __vu__ 1)
