# SPDX-License-Identifier: GPL-3.0-or-later
# LatticeMico32 board family file list (src/sys/lm32/boards/README.md).
if(NOT DEFINED XSPE_LM32B_MODEL_FILES)
    xspe_machine_revisions(lm32b ${CMAKE_CURRENT_LIST_DIR} evr)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_LM32B_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
