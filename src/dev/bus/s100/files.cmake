# SPDX-License-Identifier: GPL-3.0-or-later
# IEEE-696 / Altair S-100 bus backplane (256-port I/O, 16/24-bit bank map, VI0-VI7, front panel, phantom ROM).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/s100.lisp)
