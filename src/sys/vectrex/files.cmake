# SPDX-License-Identifier: GPL-3.0-or-later
# GCE Vectrex vector console (src/sys/vectrex/README.md).
if(NOT DEFINED XSPE_VECTREX_MODEL_FILES)
    xspe_machine_revisions(vectrex ${CMAKE_CURRENT_LIST_DIR} vectrex)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VECTREX_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vector.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
