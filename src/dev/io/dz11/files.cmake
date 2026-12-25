# SPDX-License-Identifier: GPL-3.0-or-later
# DEC DZ11 / DZV11 / DZQ11 4/8-line asynchronous serial multiplexer.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dz11.lisp)
