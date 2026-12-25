# SPDX-License-Identifier: GPL-3.0-or-later
# PC (i440FX / ISA / XenFV) board files in load order (README.md).
if(NOT DEFINED XSPE_PC_MODEL_FILES)
    xspe_machine_revisions(pc ${CMAKE_CURRENT_LIST_DIR} i440fx)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PC_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/chip.lisp
    ${CMAKE_CURRENT_LIST_DIR}/legacy.lisp
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/apic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fwcfg.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ide.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vga.lisp
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
