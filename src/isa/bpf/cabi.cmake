# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for eBPF (little/big-endian) and classic BPF.
xspe_cabi_target(bpfel
    ABI ebpf-abi
    DEFISA state.lisp
    PREDEF __bpf__ 1 __BPF__ 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(bpfeb
    ABI ebpf-abi
    ENDIAN big
    PREDEF __bpf__ 1 __BPF__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(cbpf
    ABI cbpf-auto
    ENDIAN big
    ELF OFF
    PREDEF __cbpf__ 1)
