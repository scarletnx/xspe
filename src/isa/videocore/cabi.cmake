# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Broadcom VideoCore IV (VPU scalar ELF).
xspe_cabi_target(vc4-elf
    ABI vc4-elf
    ENDIAN little
    PREDEF __vc4__ 1 __VIDEOCORE4__ 1)
