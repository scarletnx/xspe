# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for 64-bit RISC-V (LP64D).
xspe_cabi_target(riscv64-lp64d
    ABI lp64d
    DEFISA state.lisp
    AOT_MODEL rv64g
    HOST_MACRO __riscv
    PREDEF __riscv 1 __riscv_xlen 64)

xspe_cabi_target(riscv64-lp64
    ABI rv64-lp64
    DEFISA state.lisp
    PREDEF __riscv 1 __riscv_xlen 64 __riscv_float_abi_soft 1)

xspe_cabi_target(riscv64-lp64f
    ABI rv64-lp64f
    DEFISA state.lisp
    PREDEF __riscv 1 __riscv_xlen 64 __riscv_float_abi_single 1)

xspe_cabi_target(riscv32-ilp32
    ABI rv32-ilp32
    DEFISA state.lisp
    PREDEF __riscv 1 __riscv_xlen 32 __riscv_float_abi_soft 1)

xspe_cabi_target(riscv32-ilp32f
    ABI rv32-ilp32f
    DEFISA state.lisp
    PREDEF __riscv 1 __riscv_xlen 32 __riscv_float_abi_single 1)

xspe_cabi_target(riscv32-ilp32d
    ABI rv32-ilp32d
    DEFISA state.lisp
    PREDEF __riscv 1 __riscv_xlen 32 __riscv_float_abi_double 1)

xspe_cabi_target(riscv32-ilp32e
    ABI rv32-ilp32e
    DEFISA state.lisp
    PREDEF __riscv 1 __riscv_xlen 32 __riscv_abi_rve 1 __riscv_float_abi_soft 1)
