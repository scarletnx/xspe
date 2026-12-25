# SPDX-License-Identifier: GPL-3.0-or-later
# MIPS Boards family files (README.md).
if(NOT DEFINED XSPE_MIPSBRD_MODEL_FILES)
    xspe_machine_revisions(mipsbrd ${CMAKE_CURRENT_LIST_DIR} malta)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_MIPSBRD_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
