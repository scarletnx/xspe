# SPDX-License-Identifier: GPL-3.0-or-later
# Axis CRIS DevBoard file list (src/sys/cris/axis/README.md).
if(NOT DEFINED XSPE_AXISB_MODEL_FILES)
    xspe_machine_revisions(axisb ${CMAKE_CURRENT_LIST_DIR} dev88)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_AXISB_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
