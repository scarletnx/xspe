# SPDX-License-Identifier: GPL-3.0-or-later
# IBM 2400 / 3420 / 3480 / 3490 channel-attached magnetic tape control unit and drives.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/tape3420.lisp)
