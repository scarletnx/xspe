# SPDX-License-Identifier: GPL-3.0-or-later
# The 3DS's memory fill and transfer engines (src/isa/ctrxfer/README.md): where a unit lies, its format, the box filter.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/xfer.lisp)
