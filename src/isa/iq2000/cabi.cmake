# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Vitesse IQ2000/IQ10 (iq2000-elf).
xspe_cabi_target(iq2000-elf
    ABI iq2000-elf
    ENDIAN big
    PREDEF __iq2000__ 1 __IQ2000__ 1)
