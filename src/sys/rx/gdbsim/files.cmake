# SPDX-License-Identifier: GPL-3.0-or-later
# Renesas RX GDBSim board family file list (src/sys/rx/gdbsim/README.md).
if(NOT DEFINED XSPE_RXGDB_MODEL_FILES)
    xspe_machine_revisions(rxgdb ${CMAKE_CURRENT_LIST_DIR} rx62n7)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_RXGDB_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
