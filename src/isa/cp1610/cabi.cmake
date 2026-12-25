# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for General Instrument CP1610.
xspe_cabi_target(cp1610-auto
    ABI cp1610-auto
    DEFISA state.lisp
    PREDEF __cp1610__ 1 __CP1610__ 1)
