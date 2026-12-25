# SPDX-License-Identifier: GPL-3.0-or-later
# SuperH R2D-PLUS / SHIX board files in load order (README.md).
if(NOT DEFINED XSPE_R2D_MODEL_FILES)
    xspe_machine_revisions(r2d ${CMAKE_CURRENT_LIST_DIR} r2d)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_R2D_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/p4.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fpga.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm501.lisp
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
