# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for LatticeMico32 (LM32).
xspe_cabi_target(lm32-elf
    ABI lm32-elf
    DEFISA state.lisp
    PREDEF __lm32__ 1 __BIG_ENDIAN__ 1)
