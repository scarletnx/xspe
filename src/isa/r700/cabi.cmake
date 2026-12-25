# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for AMD R700 (TeraScale) shader ISA.
xspe_cabi_target(r700-terascale
    ABI r700-terascale
    DEFISA state.lisp
    ELF OFF
    PREDEF __r700__ 1 __TERASCALE__ 1)
