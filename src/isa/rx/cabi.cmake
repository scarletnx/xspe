# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Renesas RX (little-endian data ELF).
xspe_cabi_target(rx-elf
    ABI rx-elf
    ENDIAN little
    PREDEF __RX__ 1 __RX_LITTLE_ENDIAN__ 1)
