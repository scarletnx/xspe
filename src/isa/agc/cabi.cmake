# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Apollo Guidance Computer (Block II).
xspe_cabi_target(agc-auto
    ABI agc-auto
    DEFISA state.lisp
    PREDEF __agc__ 1 __AGC__ 1)
