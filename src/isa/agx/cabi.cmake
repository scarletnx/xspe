# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for Apple AGX GPUs (G13+).
xspe_cabi_target(agx-gpu
    ABI agx-gpu
    DEFISA exec.lisp
    ELF OFF
    PREDEF __agx__ 1 __APPLE_GPU__ 1)
