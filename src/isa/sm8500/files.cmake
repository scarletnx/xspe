# SPDX-License-Identifier: GPL-3.0-or-later
# Sharp SM8500 / SM8521 8-bit MCU CPU (src/isa/sm8500/README.md, package ISA.SM8500):
# state, model variants (sm8521), bus interface, ALU/bit/multiply/divide helpers,
# interrupt delivery, interpreter, and assembler.
include(${CMAKE_CURRENT_LIST_DIR}/../../core/isaframe.cmake)
xspe_isa_models(sm8500 ${CMAKE_CURRENT_LIST_DIR} sm8521)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model.lisp
    ${XSPE_SM8500_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/alu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sys.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/abi.lisp)
list(REMOVE_DUPLICATES XSPE_LISP)
