# SPDX-License-Identifier: GPL-3.0-or-later
# Loongson LS7A bridge interrupt controller (PCH-PIC) (pchpic.lisp). A machine lists dev/dev before it.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/pchpic.lisp)
