# SPDX-License-Identifier: GPL-3.0-or-later
# Nios II board family file list (src/sys/nios2/boards/README.md).
if(NOT DEFINED XSPE_NIOS2B_MODEL_FILES)
    xspe_machine_revisions(nios2b ${CMAKE_CURRENT_LIST_DIR} m50ghrd)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_NIOS2B_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
