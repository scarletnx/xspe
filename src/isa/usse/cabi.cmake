# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for PowerVR SGX543 USSE shader ISA.
xspe_cabi_target(usse-sgx
    ABI usse-sgx
    DEFISA state.lisp
    ELF OFF
    PREDEF __usse__ 1 __SGX543__ 1)
