# SPDX-License-Identifier: GPL-3.0-or-later
# RISC-V RV32 / RV64 / RV128 (src/isa/rv64): encodings against LLVM's and the
# decoder, semantics on sample values, programs run by the interpreter
# (ctil --eval, and lowered to C). gen/ against fresh runs of its generator
# are rv32_regen, rv64_regen, and rv128_regen (tools/isagen/sources.cmake).
set(rv64_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(rv64_enc ${XSPE_CORE} ${XSPE_RV64} ${rv64_t}/enc.lisp)
xspe_eval_test(rv64_sem ${XSPE_CORE} ${XSPE_RV64} ${rv64_t}/sem.lisp)
xspe_eval_test(rv64_prog ${XSPE_CORE} ${XSPE_RV64} ${rv64_t}/prog.lisp ${rv64_t}/run.lisp)
xspe_lower_test(rv64 ${XSPE_CORE} ${XSPE_RV64} ${rv64_t}/prog.lisp)

# the model and the extensions it gates
xspe_eval_test(rv64_model ${XSPE_CORE} ${XSPE_RV64} ${rv64_t}/model.lisp)
# its prices: core's generic CPU model, by what each instruction's semantics do
xspe_eval_test(rv64_cost ${XSPE_CORE} ${XSPE_RV64} ${rv64_t}/cost.lisp)

# full RV64G (all 156 encodings: I, M, A, F, D, Zicsr, Zifencei)
xspe_rv64_files(rv64g_files rv64g)
xspe_eval_test(rv64g_sem ${XSPE_CORE} ${rv64g_files} ${rv64_t}/gsem.lisp)
xspe_eval_test(rv64g_prog ${XSPE_CORE} ${rv64g_files} ${rv64_t}/gprog.lisp ${rv64_t}/run.lisp)
xspe_lower_test(rv64g ${XSPE_CORE} ${rv64g_files} ${rv64_t}/gprog.lisp)

# RV32G (XLEN = 32, all 118 encodings: RV32IMAFD + Zicsr + Zifencei)
xspe_rv64_files(rv32g_files rv32g)
xspe_eval_test(rv32_enc ${XSPE_CORE} ${rv32g_files} ${rv64_t}/rv32enc.lisp)
xspe_eval_test(rv32_sem ${XSPE_CORE} ${rv32g_files} ${rv64_t}/rv32sem.lisp)
xspe_eval_test(rv32_prog ${XSPE_CORE} ${rv32g_files} ${rv64_t}/rv32prog.lisp ${rv64_t}/run.lisp)
xspe_lower_test(rv32 ${XSPE_CORE} ${rv32g_files} ${rv64_t}/rv32prog.lisp)

# RV128G (XLEN = 128, all 173 encodings: RV128IMAFD + Zicsr + Zifencei)
xspe_rv64_files(rv128g_files rv128g)
xspe_eval_test(rv128_enc ${XSPE_CORE} ${rv128g_files} ${rv64_t}/rv128enc.lisp)
xspe_eval_test(rv128_sem ${XSPE_CORE} ${rv128g_files} ${rv64_t}/rv128sem.lisp)
xspe_eval_test(rv128_prog ${XSPE_CORE} ${rv128g_files} ${rv64_t}/rv128prog.lisp ${rv64_t}/run.lisp)
xspe_lower_test(rv128 ${XSPE_CORE} ${rv128g_files} ${rv64_t}/rv128prog.lisp)
