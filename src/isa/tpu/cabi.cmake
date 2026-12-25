# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Google TPU v1.
xspe_cabi_target(tpu-v1
    ABI tpu-v1
    DEFISA state.lisp
    ELF OFF
    PREDEF __tpu__ 1 __TPU_V1__ 1)
