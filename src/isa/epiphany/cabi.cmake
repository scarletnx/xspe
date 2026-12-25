# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Adapteva Epiphany.
xspe_cabi_target(epiphany-elf
    ABI epiphany-elf
    DEFISA model/epiphany32.lisp
    PREDEF __epiphany__ 1 __LITTLE_ENDIAN__ 1)
