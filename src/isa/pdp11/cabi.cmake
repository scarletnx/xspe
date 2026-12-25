# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for DEC PDP-11 Unix (V7 / 2.11BSD / GCC, little-endian).
xspe_cabi_target(pdp11-unix
    ABI pdp11-unix
    DEFISA model/j11.lisp
    PREDEF __pdp11__ 1 pdp11 1)
