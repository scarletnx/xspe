# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Versatile Express and Calxeda Highbank/Midway hardware description.
if(NOT DEFINED XSPE_VEXPRESS_MODEL_FILES)
    xspe_machine_revisions(vexpress ${CMAKE_CURRENT_LIST_DIR} vexpa9)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VEXPRESS_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
