# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for instructional 32-bit RISC sample ISA.
xspe_cabi_target(sample-auto
    ABI sample-auto
    DEFISA sample.lisp
    PREDEF __sample__ 1)
