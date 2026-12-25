# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for PlayStation Vita SceGxm GPU interface.
xspe_cabi_target(gxm-vita
    ABI gxm-vita
    ENDIAN little
    ELF OFF
    PREDEF __gxm__ 1 __SCE_GXM__ 1)
