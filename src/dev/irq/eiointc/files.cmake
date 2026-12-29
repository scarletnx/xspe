# SPDX-License-Identifier: GPL-3.0-or-later
# Loongson extended I/O interrupt controller, 256 inputs (eiointc.lisp). A machine lists dev/dev before it.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/eiointc.lisp)
