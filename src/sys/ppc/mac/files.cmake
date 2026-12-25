# SPDX-License-Identifier: GPL-3.0-or-later
# Apple PowerPC Mac board family files (README.md).
if(NOT DEFINED XSPE_PPCMAC_MODEL_FILES)
    xspe_machine_revisions(ppcmac ${CMAKE_CURRENT_LIST_DIR} mac99)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PPCMAC_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/macio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
