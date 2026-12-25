# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for DirectX Intermediate Language (DXIL SM 6.x).
xspe_cabi_target(dxil-sm6
    ABI dxil-sm6
    DEFISA decode.lisp
    ELF OFF
    PREDEF __DXIL__ 1 __HLSL__ 1)
