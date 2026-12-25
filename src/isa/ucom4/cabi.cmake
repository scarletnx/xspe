# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for NEC uCOM-4.
xspe_cabi_target(ucom4-auto
    ABI ucom4-auto
    ENDIAN little
    PREDEF __ucom4__ 1 __NEC_UCOM4__ 1)
