# SPDX-License-Identifier: GPL-3.0-or-later
# DEC DH11 / DHU11 / DHV11 / VH11 8/16-line DMA asynchronous multiplexer.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dh11.lisp)
