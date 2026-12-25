# SPDX-License-Identifier: GPL-3.0-or-later
# OpenRISC Virt board files in load order.
if(NOT DEFINED XSPE_VIRT_OR1K_MODEL_FILES)
    xspe_machine_revisions(virt_or1k ${CMAKE_CURRENT_LIST_DIR} virt)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VIRT_OR1K_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
