# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Atmel/Microchip AVR (standard AVR-GCC and reduced-core AVRTINY).
xspe_cabi_target(avr-gcc
    ABI avr-gcc
    DEFISA state.lisp
    PREDEF __AVR__ 1 __AVR_ARCH__ 5)

xspe_cabi_target(avr-tiny
    ABI avr-tiny
    DEFISA state.lisp
    PREDEF __AVR__ 1 __AVR_TINY__ 1 __AVR_ARCH__ 100)
