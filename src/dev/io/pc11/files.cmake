# SPDX-License-Identifier: GPL-3.0-or-later
# DEC PC11 / PR11 high-speed paper-tape reader and punch.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/pc11.lisp)
