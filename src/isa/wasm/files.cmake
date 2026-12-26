# SPDX-License-Identifier: GPL-3.0-or-later
# WebAssembly (src/isa/wasm/README.md): the encodings, editions and typing rules from the specification's SpecTec
# (gen/, tools/isagen/wasm.lisp), guest role (exec, valid) and host role (emit, cost).
# XSPE_WASM_MODEL: the edition the build loads (model/<name>.lisp)
file(GLOB xspe_wasm_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_wasm_models REPLACE "\\.lisp$" "")
set(XSPE_WASM_MODEL wasm30 CACHE STRING "WebAssembly edition: src/isa/wasm/model/<model>.lisp")
set_property(CACHE XSPE_WASM_MODEL PROPERTY STRINGS ${xspe_wasm_models})
if(NOT XSPE_WASM_MODEL IN_LIST xspe_wasm_models)
    message(FATAL_ERROR "XSPE_WASM_MODEL=${XSPE_WASM_MODEL}: no such model (${xspe_wasm_models})")
endif()
# xspe_wasm_files(<var> <model>): the description of MODEL in load order (a test of an edition calls it)
function(xspe_wasm_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var} ${d}/package.lisp ${d}/model/${model}.lisp ${d}/state.lisp ${d}/binary.lisp ${d}/gen/module.lisp
        ${d}/gen/opcodes.lisp ${d}/number.lisp ${d}/simd.lisp ${d}/memory.lisp ${d}/object.lisp ${d}/flow.lisp
        ${d}/exec.lisp ${d}/valid.lisp ${d}/emit.lisp
        ${d}/cost.lisp PARENT_SCOPE)
endfunction()
xspe_wasm_files(xspe_wasm_l ${XSPE_WASM_MODEL})
list(APPEND XSPE_LISP ${xspe_wasm_l})
