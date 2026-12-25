# SPDX-License-Identifier: GPL-3.0-or-later
# DEC CR11 / CD11 punched-card reader and LP11 / LPV11 line printer.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/cr11.lisp)
