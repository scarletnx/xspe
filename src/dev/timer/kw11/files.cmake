# SPDX-License-Identifier: GPL-3.0-or-later
# DEC KW11-L / KW11-P programmable clocks and VAX ICCS/NICR/ICR + TODR timer.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/kw11.lisp)
