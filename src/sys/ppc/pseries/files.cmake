# SPDX-License-Identifier: GPL-3.0-or-later
# PowerPC pSeries / PowerNV board family files (README.md).
if(NOT DEFINED XSPE_PSERIES_MODEL_FILES)
    xspe_machine_revisions(pseries ${CMAKE_CURRENT_LIST_DIR} pseries)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PSERIES_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/spapr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/opal.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
