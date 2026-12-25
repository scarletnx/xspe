# SPDX-License-Identifier: GPL-3.0-or-later
# IBM 3270 / 3274 local channel display controller and 3215 / 1052 console typewriter.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/ibm3270.lisp)
