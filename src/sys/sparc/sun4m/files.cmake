# SPDX-License-Identifier: GPL-3.0-or-later
# SPARC sun4m / LEON3 board family files (README.md).
if(NOT DEFINED XSPE_SUN4M_MODEL_FILES)
    xspe_machine_revisions(sun4m ${CMAKE_CURRENT_LIST_DIR} ss5)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_SUN4M_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/slavio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/grlib.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
