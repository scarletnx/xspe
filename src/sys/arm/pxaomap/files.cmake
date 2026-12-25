# SPDX-License-Identifier: GPL-3.0-or-later
# ARM handheld and legacy SoC board family hardware description.
if(NOT DEFINED XSPE_PXAOMAP_MODEL_FILES)
    xspe_machine_revisions(pxaomap ${CMAKE_CURRENT_LIST_DIR} mainst)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PXAOMAP_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
