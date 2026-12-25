# SPDX-License-Identifier: GPL-3.0-or-later
# TriCore TriBoard family file list (src/sys/tricore/triboard/README.md).
if(NOT DEFINED XSPE_TRIBRD_MODEL_FILES)
    xspe_machine_revisions(tribrd ${CMAKE_CURRENT_LIST_DIR} testbrd)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_TRIBRD_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
