# SPDX-License-Identifier: GPL-3.0-or-later
# The PCs' files in load order (README.md): the build's PCs (XSPE_PC_MODELS, machine.cmake) are rows of models.lisp.
if(NOT DEFINED XSPE_PC_SELECT)
    include(${CMAKE_CURRENT_LIST_DIR}/select.cmake)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/table.lisp
    ${XSPE_PC_SELECT}
    ${CMAKE_CURRENT_LIST_DIR}/models.lisp
    ${CMAKE_CURRENT_LIST_DIR}/devices.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/facts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rom.lisp
    ${CMAKE_CURRENT_LIST_DIR}/chip.lisp
    ${CMAKE_CURRENT_LIST_DIR}/legacy.lisp
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/apic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fwcfg.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ide.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vga.lisp
    ${CMAKE_CURRENT_LIST_DIR}/real.lisp
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
if(XSPE_X86_SYSTEM)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/cpu64.lisp)
endif()
