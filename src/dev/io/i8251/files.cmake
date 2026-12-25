# SPDX-License-Identifier: GPL-3.0-or-later
# Intel 8251 / 8251A Programmable Communication Interface (USART).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/i8251.lisp)
