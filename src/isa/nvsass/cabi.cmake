# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for NVIDIA SASS (Maxwell SM53 through Blackwell SM121f).
xspe_cabi_target(nvsass-cuda
    ABI nvsass-cuda
    DEFISA sm53-state.lisp
    ELF OFF
    PREDEF __nvsass__ 1 __NV_SASS__ 1 __LP64__ 1)
