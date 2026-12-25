# SPDX-License-Identifier: GPL-3.0-or-later
# m68k ColdFire & NeXT board family file list (src/sys/m68k/boards/README.md).
if(NOT DEFINED XSPE_M68KB_MODEL_FILES)
    xspe_machine_revisions(m68kb ${CMAKE_CURRENT_LIST_DIR} mcf5208)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_M68KB_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
