# SPDX-License-Identifier: GPL-3.0-or-later
# DEC UNIBUS & Q-bus adapter (UBA/QBA).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/unibus.lisp)
