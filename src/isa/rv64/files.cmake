# SPDX-License-Identifier: GPL-3.0-or-later
# RISC-V RV64 (src/isa/rv64/README.md): the encodings of RV64G from
# riscv-opcodes (gen/, tools/rvgen), full RV64G semantics (I, M, A, F, D,
# Zicsr, Zifencei), the guest role (exec, asm) and the host role's encoders
# (enc) and prices (cost).
# XSPE_RV64_MODEL: the RISC-V model the build loads (model/<name>.lisp)
file(GLOB xspe_rv64_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_rv64_models REPLACE "\\.lisp$" "")
set(XSPE_RV64_MODEL rv64i CACHE STRING "RISC-V model: src/isa/rv64/model/<model>.lisp")
set_property(CACHE XSPE_RV64_MODEL PROPERTY STRINGS ${xspe_rv64_models})
if(NOT XSPE_RV64_MODEL IN_LIST xspe_rv64_models)
    message(FATAL_ERROR "XSPE_RV64_MODEL=${XSPE_RV64_MODEL}: no such model (${xspe_rv64_models})")
endif()
function(xspe_rv64_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/state.lisp
        ${d}/model/${model}.lisp
        ${d}/defrv.lisp
        ${d}/gen/opcodes.lisp
        ${d}/rv64i.lisp
        ${d}/rv64m.lisp
        ${d}/rv64a.lisp
        ${d}/rv64f.lisp
        ${d}/rv64d.lisp
        ${d}/rv64zicsr.lisp
        ${d}/exec.lisp
        ${d}/enc.lisp
        ${d}/asm.lisp
        ${d}/cost.lisp
        PARENT_SCOPE)
endfunction()
xspe_rv64_files(xspe_rv64_model_files ${XSPE_RV64_MODEL})
list(APPEND XSPE_LISP ${xspe_rv64_model_files})
