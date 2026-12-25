# SPDX-License-Identifier: GPL-3.0-or-later
# Adapteva Epiphany (src/isa/epiphany/README.md): 16/32-bit little-endian RISC/FPU
# encodings generated from GNU binutils opcodes/epiphany-{desc,opc}.c
# (gen/, tools/isagen/epiphany.lisp), full semantics across all 200 canonical encodings.
file(GLOB xspe_epiphany_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_epiphany_models REPLACE "\\.lisp$" "")
set(XSPE_EPIPHANY_MODEL epiphany32 CACHE STRING "Epiphany model: src/isa/epiphany/model/<model>.lisp")
set_property(CACHE XSPE_EPIPHANY_MODEL PROPERTY STRINGS ${xspe_epiphany_models})
if(NOT XSPE_EPIPHANY_MODEL IN_LIST xspe_epiphany_models)
    message(FATAL_ERROR "XSPE_EPIPHANY_MODEL=${XSPE_EPIPHANY_MODEL}: no such model (${xspe_epiphany_models})")
endif()
function(xspe_epiphany_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/state.lisp
        ${d}/model/${model}.lisp
        ${d}/defep.lisp
        ${d}/gen/opcodes.lisp
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/flow.lisp
        ${d}/fpu.lisp
        ${d}/exec.lisp
        ${d}/enc.lisp
        ${d}/asm.lisp
        ${d}/cost.lisp
        ${d}/abi.lisp
        PARENT_SCOPE)
endfunction()
xspe_epiphany_files(xspe_epiphany_model_files ${XSPE_EPIPHANY_MODEL})
list(APPEND XSPE_LISP ${xspe_epiphany_model_files})
