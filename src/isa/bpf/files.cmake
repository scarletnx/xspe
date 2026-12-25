# SPDX-License-Identifier: GPL-3.0-or-later
set(bpf_dir ${CMAKE_CURRENT_LIST_DIR})
list(APPEND XSPE_LISP ${bpf_dir}/package.lisp ${bpf_dir}/state.lisp
    ${bpf_dir}/model/ebpf.lisp ${bpf_dir}/model/cbpf.lisp ${bpf_dir}/alu.lisp
    ${bpf_dir}/memory.lisp ${bpf_dir}/flow.lisp ${bpf_dir}/gen/opcodes.lisp
    ${bpf_dir}/exec.lisp ${bpf_dir}/asm.lisp ${bpf_dir}/cost.lisp ${bpf_dir}/abi.lisp)
