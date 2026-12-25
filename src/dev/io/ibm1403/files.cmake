# SPDX-License-Identifier: GPL-3.0-or-later
# IBM 1403 / 3211 channel-attached line printer and 2540 / 2501 / 3505 / 3525 card reader/punch.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/ibm1403.lisp)
