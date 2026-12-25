# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for TI MSP430 (16-bit small EABI) and MSP430X (20-bit large EABI).
xspe_cabi_target(msp430-eabi
    ABI msp430-eabi
    DEFISA state.lisp
    PREDEF __MSP430__ 1 __MSP430_ABI_EABI__ 1)

xspe_cabi_target(msp430x-eabi
    ABI msp430x-eabi
    DEFISA state.lisp
    PREDEF __MSP430__ 1 __MSP430X__ 1 __MSP430X_LARGE__ 1 __MSP430_ABI_EABI__ 1)
