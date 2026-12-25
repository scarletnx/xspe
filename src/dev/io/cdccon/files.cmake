# SPDX-License-Identifier: GPL-3.0-or-later
# CDC DD60 / 6602 / 6612 dual-CRT operator console and CDC 405/415/512/580 unit-record peripherals.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/cdccon.lisp)
