# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Intel iAPX 432 General Data Processor.
xspe_cabi_target(i432-gdp
    ABI i432-gdp
    DEFISA state.lisp
    PREDEF __i432__ 1 __iAPX432__ 1)
