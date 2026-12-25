# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Sony SPC700 (S-SMP).
xspe_cabi_target(spc700-auto
    ABI spc700-auto
    DEFISA state.lisp
    PREDEF __spc700__ 1 __SPC700__ 1)
