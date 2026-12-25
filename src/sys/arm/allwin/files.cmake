# SPDX-License-Identifier: GPL-3.0-or-later
# Allwinner A10/H3/R40 board family hardware description.
if(NOT DEFINED XSPE_ALLWIN_MODEL_FILES)
    xspe_machine_revisions(allwin ${CMAKE_CURRENT_LIST_DIR} orangepi)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_ALLWIN_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
