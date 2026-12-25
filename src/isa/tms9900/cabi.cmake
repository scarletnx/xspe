# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Texas Instruments TMS9900 (big-endian workspace ABI).
xspe_cabi_target(tms9900-elf
    ABI tms9900-elf
    DEFISA state.lisp
    PREDEF __TMS9900__ 1 __tms9900__ 1 __BIG_ENDIAN__ 1)
