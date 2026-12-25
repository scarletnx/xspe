# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Qualcomm Adreno ir3 (a6xx-a8xx).
xspe_cabi_target(adreno-ir3
    ABI adreno-ir3
    DEFISA ir3.lisp
    ELF OFF
    PREDEF __adreno__ 1 __ir3__ 1)
