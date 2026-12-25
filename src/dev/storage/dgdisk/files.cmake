# SPDX-License-Identifier: GPL-3.0-or-later
# Data General Nova / Eclipse DKP, DKC, DP disk and MTA magnetic tape controllers.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dgdisk.lisp)
