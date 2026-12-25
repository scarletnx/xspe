# SPDX-License-Identifier: GPL-3.0-or-later
# CDC 6681 / 6638 / 6603 / 7154 / 844 / 885 disk controller and 607 / 669 / 679 tape controller.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/cdc6681.lisp)
