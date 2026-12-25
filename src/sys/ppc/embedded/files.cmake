# SPDX-License-Identifier: GPL-3.0-or-later
# PowerPC Embedded / PReP board family files (README.md).
if(NOT DEFINED XSPE_PPCEMB_MODEL_FILES)
    xspe_machine_revisions(ppcemb ${CMAKE_CURRENT_LIST_DIR} ppce500)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PPCEMB_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
