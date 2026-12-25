# SPDX-License-Identifier: GPL-3.0-or-later
# DEC DL11 / KL11 / DLV11 asynchronous serial console & line interface.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dl11.lisp)
