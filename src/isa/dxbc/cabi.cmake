# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for DirectX Bytecode (DXBC SM 5.0/5.1).
xspe_cabi_target(dxbc-sm5
    ABI dxbc-sm5
    DEFISA definsn.lisp
    ELF OFF
    PREDEF __DXBC__ 1 __HLSL__ 1)
