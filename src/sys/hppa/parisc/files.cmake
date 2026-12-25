# SPDX-License-Identifier: GPL-3.0-or-later
# HP PA-RISC (B160L / C3700) board files in load order (README.md).
if(NOT DEFINED XSPE_PARISC_MODEL_FILES)
    xspe_machine_revisions(parisc ${CMAKE_CURRENT_LIST_DIR} b160l)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PARISC_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/lasi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/astro.lisp
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
