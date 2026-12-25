# SPDX-License-Identifier: GPL-3.0-or-later
# DEC RH11 / RH70 / RH780 MASSBUS adapter (MBA).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/massbus.lisp)
