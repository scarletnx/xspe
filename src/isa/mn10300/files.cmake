# SPDX-License-Identifier: GPL-3.0-or-later
# Matsushita/Panasonic MN10300 / AM33 / AM33-2 (src/isa/mn10300/README.md):
# encodings generated from GNU binutils include/opcode/mn10300.h and
# opcodes/m10300-opc.c (gen/, tools/isagen/mn10300.lisp), complete semantics
# across am33_2, am33 and mn10300 models.
file(GLOB xspe_mn10300_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_mn10300_models REPLACE "\\.lisp$" "")
set(XSPE_MN10300_MODEL am33_2 CACHE STRING "MN10300 model: src/isa/mn10300/model/<model>.lisp")
set_property(CACHE XSPE_MN10300_MODEL PROPERTY STRINGS ${xspe_mn10300_models})
if(NOT XSPE_MN10300_MODEL IN_LIST xspe_mn10300_models)
    message(FATAL_ERROR "XSPE_MN10300_MODEL=${XSPE_MN10300_MODEL}: no such model (${xspe_mn10300_models})")
endif()
function(xspe_mn10300_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/state.lisp
        ${d}/model/${model}.lisp
        ${d}/defmn.lisp
        ${d}/gen/opcodes.lisp
        ${d}/mem.lisp
        ${d}/alu.lisp
        ${d}/dsp.lisp
        ${d}/fpu.lisp
        ${d}/flow.lisp
        ${d}/exec.lisp
        ${d}/enc.lisp
        ${d}/asm.lisp
        ${d}/cost.lisp
        ${d}/abi.lisp
        PARENT_SCOPE)
endfunction()
xspe_mn10300_files(xspe_mn10300_model_files ${XSPE_MN10300_MODEL})
list(APPEND XSPE_LISP ${xspe_mn10300_model_files})
