# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Cortex-M board family hardware description.
if(NOT DEFINED XSPE_CORTEXM_MODEL_FILES)
    xspe_machine_revisions(cortexm ${CMAKE_CURRENT_LIST_DIR} mps2an385)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORTEXM_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
