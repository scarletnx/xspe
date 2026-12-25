# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Midway 8080 pixel shifter ISA.
xspe_cabi_target(mw8080-auto
    ABI mw8080-auto
    DEFISA pixel.lisp
    PREDEF __mw8080__ 1)
