# SPDX-License-Identifier: GPL-3.0-or-later
# Xtensa Virt board files in load order.
if(NOT DEFINED XSPE_VIRT_XTENSA_MODEL_FILES)
    xspe_machine_revisions(virt_xtensa ${CMAKE_CURRENT_LIST_DIR} virt)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VIRT_XTENSA_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
