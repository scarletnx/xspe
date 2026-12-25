# SPDX-License-Identifier: GPL-3.0-or-later
# The General Instrument CP1610 16-bit microprocessor (src/isa/cp1610/README.md,
# package ISA.CP1610): 10-bit decles, R0-R7 (R4/R5 auto-inc, R6 stack, R7 PC),
# S/Z/O/C/I/D flags with SDBD double-byte mode, bus callbacks, full decoder/executor,
# and compile-time assembler.
include(${CMAKE_CURRENT_LIST_DIR}/../../core/isaframe.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model/cp1610.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/abi.lisp)
