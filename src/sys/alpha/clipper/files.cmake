# SPDX-License-Identifier: GPL-3.0-or-later
# Alpha Clipper board files in load order (README.md).
if(NOT DEFINED XSPE_CLIPPER_MODEL_FILES)
    xspe_machine_revisions(clipper ${CMAKE_CURRENT_LIST_DIR} clipper)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CLIPPER_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/typhoon.lisp
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/isa.lisp
    ${CMAKE_CURRENT_LIST_DIR}/srm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
