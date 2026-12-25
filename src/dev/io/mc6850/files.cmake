# SPDX-License-Identifier: GPL-3.0-or-later
# Motorola MC6850 Asynchronous Communications Interface Adapter (ACIA).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/mc6850.lisp)
