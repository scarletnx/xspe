# SPDX-License-Identifier: GPL-3.0-or-later
# LoongArch Virt board files in load order: the devicetree library (src/lib/fdt), which only this list needs, then its own.
if(NOT DEFINED XSPE_VIRT_LOONG_MODEL_FILES)
    xspe_machine_revisions(virt_loong ${CMAKE_CURRENT_LIST_DIR} virt)
endif()
list(APPEND XSPE_LISP
    ${XSPE_FDT}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VIRT_LOONG_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tree.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
