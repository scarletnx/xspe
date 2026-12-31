# SPDX-License-Identifier: GPL-3.0-or-later
# The flash chips of PC firmware (romflash.lisp): Intel boot block, SST and Winbond page write, SST and AMD sector erase, 28F0x0 bulk erase. A machine lists dev/dev before it.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/romflash.lisp)
