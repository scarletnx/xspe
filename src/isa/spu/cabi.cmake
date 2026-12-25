# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Cell Broadband Engine SPU (big-endian ELF).
xspe_cabi_target(cell-spu
    ABI cell-spu
    DEFISA state.lisp
    PREDEF __SPU__ 1 __spu__ 1 __BIG_ENDIAN__ 1)
