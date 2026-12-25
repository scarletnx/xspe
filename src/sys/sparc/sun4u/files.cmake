# SPDX-License-Identifier: GPL-3.0-or-later
# SPARC64 sun4u / sun4v / Niagara board family files (README.md).
if(NOT DEFINED XSPE_SUN4U_MODEL_FILES)
    xspe_machine_revisions(sun4u ${CMAKE_CURRENT_LIST_DIR} sun4u)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_SUN4U_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hv.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
