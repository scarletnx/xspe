# SPDX-License-Identifier: GPL-3.0-or-later
# CDC 6000 / Cyber 170 / 180 12-bit PPU I/O channel controller and 3000/1604 channel multiplexer.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/cdcchan.lisp)
