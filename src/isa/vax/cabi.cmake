# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for DEC VAX 4BSD / NetBSD / ELF (little-endian).
xspe_cabi_target(vax-bsd
    ABI vax-bsd
    DEFISA model/vax780.lisp
    PREDEF __vax__ 1 vax 1)
