# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Versatile, RealView, and Integrator/CP hardware description.
if(NOT DEFINED XSPE_VERSATIL_MODEL_FILES)
    xspe_machine_revisions(versatil ${CMAKE_CURRENT_LIST_DIR} verspb)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VERSATIL_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
