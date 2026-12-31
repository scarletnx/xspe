# SPDX-License-Identifier: GPL-3.0-or-later
# The PSP Graphics Engine (GE) as an ISA (src/isa/ge/README.md): generated
# pspsdk opcode/constant tables, GE architectural state, and declarative DEFINSN
# command encodings, decoder, and executor.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/opcodes.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cmd.lisp)
