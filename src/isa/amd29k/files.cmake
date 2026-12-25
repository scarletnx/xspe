# SPDX-License-Identifier: GPL-3.0-or-later
# The AMD Am29000 / Am29050 RISC family (src/isa/amd29k/README.md, package ISA.AMD29K): one
# description instantiated for each CPU model of XSPE_AMD29K_MODELS
# (model/<name>.lisp), both by default (am29000, am29050).
# Encodings from GNU binutils 2.15 include/opcode/a29k.h (gen/, tools/isagen/amd29k.lisp).
xspe_isa_models(amd29k ${CMAKE_CURRENT_LIST_DIR} am29000 am29050)
function(xspe_amd29k_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files amd29k ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files})
    list(APPEND l ${d}/state.lisp ${d}/defa29k.lisp ${d}/gen/opcodes.lisp
        ${d}/alu.lisp ${d}/mem.lisp ${d}/flow.lisp ${d}/fpu.lisp
        ${d}/exec.lisp ${d}/enc.lisp ${d}/asm.lisp ${d}/cost.lisp ${d}/abi.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()
xspe_amd29k_files(xspe_amd29k_l "${XSPE_AMD29K_MODELS}")
list(APPEND XSPE_LISP ${xspe_amd29k_l})
